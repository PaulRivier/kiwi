module Kiwi.McpSpec (mcpSpec) where

import           Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BLC
import           Data.IORef (modifyIORef, newIORef, readIORef)
import           Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Types as Net
import qualified Network.Wai as Wai
import qualified Network.Wai.Test as WT
import qualified System.FilePath as FP
import           Test.Hspec

import qualified Kiwi.Auth as Auth
import           Kiwi.Mcp (ApiRequest (..), McpAnswer (..), handleMessage, instructions)
import           Kiwi.Types
import           TestUtils


mcpSpec :: Spec
mcpSpec = do
  let -- a fake API: answers the guide, and gives the request it got
      backend calls req = do
        let path = apiPath req
        modifyIORef calls (req :)
        return $ case path of
          "/api/guide" -> (200, [], "the guide")
          "/api/page-body/s/p" -> (200, [("etag", "\"abc\""), ("kiwi-lines", "1-3")], "x\ny\nz\n")
          "/api/page-meta/s/p" -> (200, [("etag", "\"def\"")], "title: P\n")
          "/api/page-body/s/none" -> (404, [], "no page s/none")
          _ -> (200, [], "ok")
      -- a message with headers: its answer and the requests to the API
      runWith headers msg = do
        calls <- newIORef []
        a <- handleMessage (backend calls) headers (BLC.pack msg)
        (,) a . reverse <$> readIORef calls
      -- a legacy message without headers: its JSON answer
      run msg = do
        (a, calls) <- runWith [] msg
        return (case a of
                  JsonAnswer st v | st == Net.status200 -> Just v
                  _ -> Nothing, calls)
      -- a stateless message: its status and JSON answer, with the headers of
      -- its version and method, and the ones given
      modern method more params = do
        let meta = "\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\
                   \\"io.modelcontextprotocol/clientCapabilities\":{}}"
        (a, _) <- runWith ([("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", BLC.toStrict $ BLC.pack method)] ++ more)
                    ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"" ++ method ++ "\",\"params\":{" ++ meta ++ params ++ "}}")
        return $ case a of
          JsonAnswer st v -> (Net.statusCode st, v)
          other -> error ("not a JSON answer: " ++ show other)
      errorOf = (\a -> field "error" a >>= field "code")

  it "initializes with short instructions (the guide read with its tool), in the version of the client" $ do
    (Just a, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\
                    \\"params\":{\"protocolVersion\":\"2025-03-26\",\"capabilities\":{}}}"
    (result a >>= field "instructions") `shouldBe` Just (A.String instructions)
    instructions `shouldSatisfy` T.isInfixOf "call the tool guide first"
    (result a >>= field "protocolVersion") `shouldBe` Just (A.String "2025-03-26")
    field "id" a `shouldBe` Just (A.Number 1)

  it "answers initialize in 2025-11-25, the latest legacy version" $ do
    (Just a, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\
                    \\"params\":{\"protocolVersion\":\"2025-11-25\",\"capabilities\":{}}}"
    (result a >>= field "protocolVersion") `shouldBe` Just (A.String "2025-11-25")
    (Just b, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\
                    \\"params\":{\"protocolVersion\":\"2099-01-01\",\"capabilities\":{}}}"
    (result b >>= field "protocolVersion") `shouldBe` Just (A.String "2025-11-25")
    field "resultType" (fromMaybe A.Null $ result b) `shouldBe` Nothing

  it "answers a legacy request with the header of an unknown version as text, a newer client then falling back" $ do
    (a, _) <- runWith [("MCP-Protocol-Version", "2099-01-01")] "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\"}"
    a `shouldBe` UnknownVersion "2099-01-01"

  it "discovers the server in the stateless protocol (2026-07-28)" $ do
    (st, a) <- modern "server/discover" [] ""
    st `shouldBe` 200
    (result a >>= field "resultType") `shouldBe` Just (A.String "complete")
    (result a >>= field "supportedVersions")
      `shouldBe` Just (A.toJSON ["2026-07-28", "2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05" :: T.Text])
    (result a >>= field "_meta" >>= field "io.modelcontextprotocol/serverInfo" >>= field "name")
      `shouldBe` Just (A.String "kiwi")
    (result a >>= field "instructions") `shouldBe` Just (A.String instructions)
    (result a >>= field "ttlMs") `shouldBe` Just (A.Number 7200000)
    (result a >>= field "cacheScope") `shouldBe` Just (A.String "private")

  it "lists and calls the tools in the stateless protocol" $ do
    (st, l) <- modern "tools/list" [] ""
    st `shouldBe` 200
    (result l >>= field "resultType") `shouldBe` Just (A.String "complete")
    (result l >>= field "cacheScope") `shouldBe` Just (A.String "private")
    (result l >>= field "ttlMs") `shouldBe` Just (A.Number 7200000)
    fmap length (do A.Array ts <- result l >>= field "tools"; return ts) `shouldBe` Just 13
    (st', c) <- modern "tools/call" [("Mcp-Name", "guide")] ",\"name\":\"guide\",\"arguments\":{}"
    st' `shouldBe` 200
    (result c >>= field "resultType") `shouldBe` Just (A.String "complete")
    (result c >>= field "isError") `shouldBe` Just (A.Bool False)
    -- the name written in base64
    (_, b) <- modern "tools/call" [("Mcp-Name", "=?base64?Z3VpZGU=?=")] ",\"name\":\"guide\",\"arguments\":{}"
    (result b >>= field "isError") `shouldBe` Just (A.Bool False)
    -- an unknown tool: the error of tools/call, at 200
    (st'', u) <- modern "tools/call" [("Mcp-Name", "nope")] ",\"name\":\"nope\""
    (st'', errorOf u) `shouldBe` (200, Just (A.Number (-32602)))

  it "checks the _meta, the version and the headers of a stateless request, in this order" $ do
    -- the header of the stateless version without _meta
    (a, _) <- runWith [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/list")]
                "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\",\"params\":{\"_meta\":{}}}"
    case a of
      JsonAnswer st v -> (Net.statusCode st, errorOf v) `shouldBe` (400, Just (A.Number (-32602)))
      other -> expectationFailure (show other)
    -- an unknown version in _meta: the versions known, whatever the headers
    (b, _) <- runWith [] "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\",\"params\":{\"_meta\":{\
                         \\"io.modelcontextprotocol/protocolVersion\":\"2099-01-01\",\
                         \\"io.modelcontextprotocol/clientCapabilities\":{}}}}"
    case b of
      JsonAnswer st v -> do
        (Net.statusCode st, errorOf v) `shouldBe` (400, Just (A.Number (-32022)))
        (field "error" v >>= field "data" >>= field "requested") `shouldBe` Just (A.String "2099-01-01")
        (field "error" v >>= field "data" >>= field "supported" >>= \case A.Array xs -> Just (length xs); _ -> Nothing)
          `shouldBe` Just 5
      other -> expectationFailure (show other)
    -- the headers
    let mismatch r = do
          (st, v) <- r
          (st, errorOf v) `shouldBe` (400, Just (A.Number (-32020)))
          return (field "error" v >>= field "message")
    (b', _) <- runWith [("Mcp-Method", "tools/list")]
                 "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\",\"params\":{\"_meta\":{\
                 \\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\
                 \\"io.modelcontextprotocol/clientCapabilities\":{}}}}"
    case b' of
      JsonAnswer st v -> do
        (Net.statusCode st, errorOf v) `shouldBe` (400, Just (A.Number (-32020)))
        (field "error" v >>= field "message")
          `shouldBe` Just (A.String "Header mismatch: MCP-Protocol-Version header is missing")
      other -> expectationFailure (show other)
    m <- mismatch $ do
      (a', _) <- runWith [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", "tools/call")]
                   "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\",\"params\":{\"_meta\":{\
                   \\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\
                   \\"io.modelcontextprotocol/clientCapabilities\":{}}}}"
      case a' of
        JsonAnswer st v -> return (Net.statusCode st, v)
        other -> error (show other)
    m `shouldBe` Just (A.String "Header mismatch: Mcp-Method header value 'tools/call' does not match body value 'tools/list'")
    _ <- mismatch $ modern "tools/call" [] ",\"name\":\"guide\""
    n <- mismatch $ modern "tools/call" [("Mcp-Name", "search")] ",\"name\":\"guide\""
    n `shouldBe` Just (A.String "Header mismatch: Mcp-Name header value 'search' does not match body value 'guide'")

  it "does not know initialize, ping nor the other methods in the stateless protocol" $ do
    mapM_ (\method -> do
             (st, a) <- modern method [] ""
             (st, errorOf a) `shouldBe` (404, Just (A.Number (-32601))))
          ["initialize", "ping", "resources/list"]

  it "ignores the notifications, and refuses the unknown methods" $ do
    (none, _) <- run "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"
    none `shouldBe` Nothing
    (Just a, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":\"x\",\"method\":\"resources/list\"}"
    (field "error" a >>= field "code") `shouldBe` Just (A.Number (-32601))
    (Just b, _) <- run "not json"
    (field "error" b >>= field "code") `shouldBe` Just (A.Number (-32700))

  it "lists the tools" $ do
    (Just a, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}"
    let names = do A.Array ts <- result a >>= field "tools"
                   return [ n | t <- foldr (:) [] ts, Just (A.String n) <- [field "name" t] ]
    names `shouldBe` Just [ "search", "facets", "list_pages", "read_page_meta", "write_page_meta"
                          , "read_page_body", "edit_page_body_by_replace", "edit_page_body_by_lines"
                          , "write_page_body"
                          , "create_page", "edit_metadata", "check_metadata", "guide" ]
    -- a title and the hints of what each tool does
    let hintsOf n = do
          A.Array ts <- result a >>= field "tools"
          t : _ <- Just [ t | t <- foldr (:) [] ts, field "name" t == Just (A.String n) ]
          an <- field "annotations" t
          return (field "title" t, field "readOnlyHint" an, field "destructiveHint" an)
    hintsOf "search" `shouldBe` Just (Just (A.String "Search the wiki"), Just (A.Bool True), Nothing)
    hintsOf "create_page" `shouldBe` Just (Just (A.String "Create a page"), Just (A.Bool False), Just (A.Bool False))
    hintsOf "edit_page_body_by_replace"
      `shouldBe` Just (Just (A.String "Replace passages of a page"), Just (A.Bool False), Just (A.Bool True))
    hintsOf "read_page_meta" `shouldBe` Just (Just (A.String "Read the header of a page"), Just (A.Bool True), Nothing)
    hintsOf "check_metadata" `shouldBe` Just (Just (A.String "Check a metadata script"), Just (A.Bool True), Nothing)

  it "checks a metadata script with check_metadata, and applies it with edit_metadata" $ do
    (_, checks) <- run "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"check_metadata\",\"arguments\":{\"script\":\"pages *\"}}}"
    checks `shouldBe` [ApiRequest "POST" "/api/metadata" [("check", "yes")] [] "pages *"]
    (_, applies) <- run "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/call\",\"params\":{\
                        \\"name\":\"edit_metadata\",\"arguments\":{\"script\":\"pages *\",\"check\":true}}}"
    applies `shouldBe` [ApiRequest "POST" "/api/metadata" [] [] "pages *"]
    (_, guides) <- run "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"guide\",\"arguments\":{\"topic\":\"metadata-scripts\"}}}"
    guides `shouldBe` [ApiRequest "GET" "/api/guide" [("topic", "metadata-scripts")] [] ""]

  it "calls the API, and gives its text with the hash of a page" $ do
    (as, calls) <- run "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"list_pages\",\"arguments\":{\"sources\":[\"s\"],\"tags\":[\"a > b\"],\
                       \\"fields\":{\"zone\":\"north\"},\"has_fields\":[\"author\"],\
                       \\"show\":[\"title\",\"zone\"],\"pages\":[\"s/p\"],\"limit\":5}}}"
    fmap toolText as `shouldBe` Just (Just "ok")
    calls `shouldBe` [ApiRequest "GET" "/api/pages" [ ("source", "s"), ("tag", "a > b")
                                                    , ("m.zone", "north"), ("has", "author")
                                                    , ("page", "s/p"), ("show", "title,zone")
                                                    , ("limit", "5") ] [] ""]
    (_, facetCalls) <- run "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\
                           \\"name\":\"facets\",\"arguments\":{\"tags\":[\"sport\",\"cuisine\"]}}}"
    facetCalls `shouldBe` [ApiRequest "GET" "/api/facets" [("tag", "sport"), ("tag", "cuisine")] [] ""]
    (Just p, bodyCalls) <- run "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\
                    \\"name\":\"read_page_body\",\"arguments\":{\"page\":\"s/p\",\"part\":\"lines\",\
                    \\"from\":1,\"to\":3,\"numbered\":true}}}"
    toolText p `shouldBe` Just "hash: abc\nlines: 1-3\n---\nx\ny\nz\n"
    isError p `shouldBe` Just (A.Bool False)
    bodyCalls `shouldBe` [apiGetReq "/api/page-body/s/p" [ ("part", "lines"), ("from", "1"), ("to", "3")
                                                         , ("numbered", "yes") ]]
    (Just m, metaCalls) <- run "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\
                    \\"name\":\"read_page_meta\",\"arguments\":{\"page\":\"s/p\"}}}"
    toolText m `shouldBe` Just "hash: def\n---\ntitle: P\n"
    metaCalls `shouldBe` [apiGetReq "/api/page-meta/s/p" []]

  it "gives the errors of the API and of the arguments as tool errors" $ do
    (Just a, _) <- run "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\
                    \\"name\":\"read_page_body\",\"arguments\":{\"page\":\"s/none\"}}}"
    toolText a `shouldBe` Just "error 404: no page s/none"
    isError a `shouldBe` Just (A.Bool True)
    (Just b, calls) <- run "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\
                        \\"name\":\"read_page_meta\",\"arguments\":{\"page\":\"nope\"}}}"
    fmap (T.isPrefixOf "invalid page") (toolText b) `shouldBe` Just True
    calls `shouldBe` []

  it "sends the edits of a body as JSON, a new body or header with its hash, a new page as JSON" $ do
    (_, calls) <- run "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\
                      \\"name\":\"edit_page_body_by_replace\",\"arguments\":{\"page\":\"s/p\",\
                      \\"edits\":[{\"old\":\"a\",\"new\":\"b\"}],\"message\":\"why\"}}}"
    map (\r -> (apiMethod r, apiPath r, apiParams r, apiBody r)) calls
      `shouldBe` [("PATCH", "/api/page-body/s/p", [("message", "why")], "{\"edits\":[{\"new\":\"b\",\"old\":\"a\"}]}")]
    (_, byLines) <- run "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"tools/call\",\"params\":{\
                        \\"name\":\"edit_page_body_by_lines\",\"arguments\":{\"page\":\"s/p\",\"hash\":\"abc\",\
                        \\"edits\":[{\"from\":2,\"to\":3,\"new\":\"b\"}]}}}"
    map (\r -> (apiMethod r, apiPath r, apiHeaders r, apiBody r)) byLines
      `shouldBe` [ ( "PATCH", "/api/page-body/s/p"
                   , [("Content-Type", "application/json"), ("If-Match", "\"abc\"")]
                   , "{\"lines\":[{\"from\":2,\"new\":\"b\",\"to\":3}]}" ) ]
    (_, puts) <- run "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/call\",\"params\":{\
                     \\"name\":\"write_page_body\",\"arguments\":{\"page\":\"s/p\",\"hash\":\"abc\",\
                     \\"body\":\"x\\n\"}}}"
    map (\r -> (apiMethod r, apiPath r, apiHeaders r, apiBody r)) puts
      `shouldBe` [("PUT", "/api/page-body/s/p", [("If-Match", "\"abc\"")], "x\n")]
    (_, metas) <- run "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/call\",\"params\":{\
                      \\"name\":\"write_page_meta\",\"arguments\":{\"page\":\"s/p\",\"hash\":\"def\",\
                      \\"meta\":\"title: T\\n\"}}}"
    map (\r -> (apiMethod r, apiPath r, apiHeaders r, apiBody r)) metas
      `shouldBe` [("PUT", "/api/page-meta/s/p", [("If-Match", "\"def\"")], "title: T\n")]
    (_, creates) <- run "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/call\",\"params\":{\
                        \\"name\":\"create_page\",\"arguments\":{\"source\":\"s\",\"meta\":\"title: T\",\
                        \\"body\":\"x\\n\"}}}"
    map (\r -> (apiMethod r, apiPath r, apiParams r, apiBody r)) creates
      `shouldBe` [("POST", "/api/pages/s", [], "{\"body\":\"x\\n\",\"meta\":\"title: T\"}")]

  -- POST /mcp, on a whole kiwi: the tools call its API in memory
  let pages = [ ("p.md", "title: Page\nuid: p\naccess: family:w\n\nHello world\n")
              , ("g.md", "title: Guide\nuid: g\naccess: family\n\nBe kind\n")
              , ("n.md", "title: Note\nsummary: A short note\nuid: n\naccess: family\nauthor: me\n\nto do\n") ]
      onKiwi test = withKiwiConfig ["agent-guide: agent-guide.md"] [("bob", "secret", ["family"])] pages $
                      \cd ss app -> do
        writeFile (FP.takeDirectory cd FP.</> "agent-guide.md") "Be kind\n"
        accs <- readIORef (accounts ss)
        made <- mapM Auth.newApiToken accs
        _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
        let token = case made of
              (t, _) : _ -> t
              [] -> error "no token"
        WT.runSession (test cd token) app
      send method headers b = WT.srequest $ WT.SRequest
        (WT.setPath Wai.defaultRequest { Wai.requestMethod = method
                                       , Wai.requestHeaders = headers } "/mcp")
        (BLC.pack b)
      post token = send "POST" . (("Authorization", "Bearer " <> TE.encodeUtf8 token) :)
      status' = Net.statusCode . WT.simpleStatus
      answer r = A.decode (WT.simpleBody r) :: Maybe A.Value

  it "serves the protocol on POST /mcp, the tools calling the API" $ onKiwi $ \cd token -> do
    i <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\
                       \\"params\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{}}}"
    liftIO $ status' i `shouldBe` 200
    liftIO $ lookup "Content-Type" (WT.simpleHeaders i)
               `shouldSatisfy` maybe False ("application/json" `BLC.isPrefixOf`) . fmap BLC.fromStrict
    liftIO $ (answer i >>= result >>= field "instructions" >>= str) `shouldBe` Just instructions
    -- the guide of the user, with the tool guide
    g <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"guide\",\"arguments\":{}}}"
    liftIO $ fmap (T.isSuffixOf "Be kind\n") (answer g >>= toolText) `shouldBe` Just True
    n <- post token [("MCP-Protocol-Version", "2025-06-18")]
              "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"
    liftIO $ (status' n, WT.simpleBody n) `shouldBe` (202, "")
    r <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"read_page_body\",\"arguments\":{\"page\":\"s/p\"}}}"
    liftIO $ (answer r >>= toolText) `shouldSatisfy` maybe False (T.isSuffixOf "---\nHello world\n")
    liftIO $ fmap (T.isPrefixOf "hash: ") (answer r >>= toolText) `shouldBe` Just True
    q <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"search\",\"arguments\":{\"query\":\"hello world\"}}}"
    liftIO $ fmap (T.isPrefixOf "1 page for hello world") (answer q >>= toolText) `shouldBe` Just True
    -- the pages having a field, with their title, summary, size and keywords by default
    ann <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\
                         \\"name\":\"list_pages\",\"arguments\":{\"has_fields\":[\"author\"]}}}"
    liftIO $ (answer ann >>= toolText) `shouldBe` Just "1 page, the most recently modified first\ns/n\n  title: Note\n  summary: A short note\n  content_size: chars=6 lines=1\n  keywords: note, short\n\n"
    -- a list sent as a string holding its JSON, as some clients do
    annStr <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\
                            \\"name\":\"list_pages\",\"arguments\":{\"has_fields\":\"[\\\"author\\\"]\"}}}"
    liftIO $ (answer annStr >>= toolText) `shouldBe` Just "1 page, the most recently modified first\ns/n\n  title: Note\n  summary: A short note\n  content_size: chars=6 lines=1\n  keywords: note, short\n\n"
    -- an empty show: the uids alone
    uids <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\
                          \\"name\":\"list_pages\",\"arguments\":{\"has_fields\":[\"author\"],\"show\":[]}}}"
    liftIO $ (answer uids >>= toolText) `shouldBe` Just "1 page, the most recently modified first\ns/n\n"
    e <- post token [] "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\
                       \\"name\":\"edit_page_body_by_replace\",\"arguments\":{\"page\":\"s/p\",\
                       \\"edits\":[{\"old\":\"Hello\",\"new\":\"Hi\"}]}}}"
    liftIO $ (answer e >>= isError) `shouldBe` Just (A.Bool False)
    content <- liftIO $ readFile (cd FP.</> "s" FP.</> "p.md")
    liftIO $ content `shouldSatisfy` ("Hi world" `isIn`)

  it "serves the stateless protocol on POST /mcp, with the HTTP status of its errors" $ onKiwi $ \_ token -> do
    let meta v = "\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"" ++ v ++ "\",\
                 \\"io.modelcontextprotocol/clientCapabilities\":{}}"
        msg method v = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"" ++ method ++ "\",\"params\":{" ++ meta v ++ "}}"
        hs method = [("MCP-Protocol-Version", "2026-07-28"), ("Mcp-Method", method)]
    d <- post token (hs "server/discover") (msg "server/discover" "2026-07-28")
    liftIO $ status' d `shouldBe` 200
    liftIO $ (answer d >>= result >>= field "resultType") `shouldBe` Just (A.String "complete")
    c <- post token (hs "tools/call" ++ [("Mcp-Name", "guide")])
              "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\",\"params\":{\"name\":\"guide\",\"arguments\":{},\
              \\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\
              \\"io.modelcontextprotocol/clientCapabilities\":{}}}}"
    liftIO $ fmap (T.isSuffixOf "Be kind\n") (answer c >>= toolText) `shouldBe` Just True
    v <- post token [] (msg "server/discover" "2099-01-01")
    liftIO $ (status' v, answer v >>= field "error" >>= field "code") `shouldBe` (400, Just (A.Number (-32022)))
    u <- post token (hs "ping") (msg "ping" "2026-07-28")
    liftIO $ (status' u, answer u >>= field "error" >>= field "code") `shouldBe` (404, Just (A.Number (-32601)))
    n <- post token (hs "notifications/cancelled")
              ("{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{" ++ meta "2026-07-28" ++ "}}")
    liftIO $ (status' n, WT.simpleBody n) `shouldBe` (202, "")
    -- a legacy probe with the header of an unknown version: 400 as text
    t <- post token [("MCP-Protocol-Version", "2099-01-01")] "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\"}"
    liftIO $ (status' t, WT.simpleBody t) `shouldBe` (400, "unsupported protocol version: 2099-01-01")

  it "refuses no token, another origin, an unknown version, GET and DELETE" $ onKiwi $ \_ token -> do
    let ping = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}"
    none <- send "POST" [] ping
    liftIO $ status' none `shouldBe` 401
    other <- post token [("Origin", "http://evil.example")] ping
    liftIO $ status' other `shouldBe` 403
    newer <- post token [("MCP-Protocol-Version", "2099-01-01")] ping
    liftIO $ status' newer `shouldBe` 400
    batch <- post token [] ("[" ++ ping ++ "]")
    liftIO $ (answer batch >>= field "error" >>= field "code") `shouldBe` Just (A.Number (-32600))
    g <- send "GET" [] ""
    liftIO $ (status' g, lookup "Allow" (WT.simpleHeaders g)) `shouldBe` (405, Just "POST")
    d <- send "DELETE" [] ""
    liftIO $ status' d `shouldBe` 405
  where
    field k (A.Object o) = KM.lookup k o
    field _ _ = Nothing
    result = field "result"
    str (A.String t) = Just t
    str _ = Nothing
    isError a = result a >>= field "isError"
    toolText a = do
      A.Array cs <- result a >>= field "content"
      c : _ <- Just (foldr (:) [] cs)
      A.String t <- field "text" c
      return t
    isIn x y = T.pack x `T.isInfixOf` T.pack y
    apiGetReq path params = ApiRequest "GET" path params [] ""
