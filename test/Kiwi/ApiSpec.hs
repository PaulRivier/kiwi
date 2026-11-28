module Kiwi.ApiSpec (apiSpec) where

import           Control.Monad.IO.Class (liftIO)
import           Data.IORef (readIORef)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.SearchEngine as SE
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Time as Time
import qualified Network.HTTP.Types as Net
import qualified Network.HTTP.Types.URI as URI
import qualified Network.Wai as Wai
import qualified Network.Wai.Test as WT
import qualified System.Directory as D
import qualified System.FilePath as FP
import           Test.Hspec

import qualified Kiwi.Api.Search as AS
import qualified Kiwi.Auth as Auth
import qualified Kiwi.Edit as Edit
import           Kiwi.Types
import           TestUtils


apiSpec :: Spec
apiSpec = do
  -- a kiwi with accounts: ann (admin), bob (family), and a token for each one
  let pages = [ ("p.md", "title: Page\nuid: p\nsummary: About p\ntags: a > b, c\n\
                         \access: family:w, public\n\n# One\n\nHello\n\n## Two\n\nWorld\n\n\
                         \# Three\n\nEnd [q](page:q)\n")
              , ("sub/q.md", "uid: q\ntitle: Other\ntags: c\naccess: family\nzone: north\n\n\
                             \Q [p](page:p)\n")
              , ("secret.md", "uid: secret\ntitle: Secret\naccess: nobody\n\nS\n") ]
      -- a kiwi of these pages (default access: public), read by an account
      withKiwiAccounts' files test = withKiwiConfig [] [("bob", "secret", ["family"])] files $
                                       \_ ss app -> do
        accs <- readIORef (accounts ss)
        made <- mapM Auth.newApiToken accs
        _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
        let token = case made of
              (t, _) : _ -> t
              [] -> error "no token"
        WT.runSession (test (get token)) app
      onKiwi test = withKiwiConfig ["agent-guide: agent-guide.md"]
                      [("ann", "secret", ["admin"]), ("bob", "secret", ["family"])] pages $
                      \cd ss app -> do
        accs <- readIORef (accounts ss)
        made <- mapM Auth.newApiToken accs
        _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
        let tokenOf l = case [ t | (a, (t, _)) <- zip accs made, accountId a == l ] of
              t : _ -> t
              [] -> error $ "no token for " ++ T.unpack l
        WT.runSession (test cd tokenOf) app
      get token path = WT.srequest $ WT.SRequest
        (WT.setPath Wai.defaultRequest
           { Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
           path) ""
      body = TL.toStrict . TLE.decodeUtf8 . WT.simpleBody
      status = Net.statusCode . WT.simpleStatus

  it "needs a known token, or the session of an admin for a GET" $ onKiwi $ \_ _ -> do
    let plain path = WT.request $ WT.setPath Wai.defaultRequest path
        send' method path = WT.request $ WT.setPath Wai.defaultRequest { Wai.requestMethod = method } path
        login who = WT.srequest $ WT.SRequest
          (WT.setPath Wai.defaultRequest
             { Wai.requestMethod = "POST"
             , Wai.requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")] }
             "/login")
          ("username=" <> who <> "&password=secret")
    none <- plain "/api/pages"
    liftIO $ status none `shouldBe` 401
    liftIO $ lookup "WWW-Authenticate" (WT.simpleHeaders none) `shouldBe` Just "Bearer"
    wrong <- get "nope" "/api/pages"
    liftIO $ status wrong `shouldBe` 401
    -- the session of an account that is not admin: no
    _ <- login "bob"
    bob <- plain "/api/pages"
    liftIO $ status bob `shouldBe` 401
    _ <- send' "POST" "/logout"
    -- the session of an admin: the reads, not the writes
    _ <- login "ann"
    ann <- plain "/api/pages"
    liftIO $ status ann `shouldBe` 200
    liftIO $ body ann `shouldSatisfy` T.isInfixOf "s/secret"
    write <- send' "POST" "/api/metadata"
    liftIO $ status write `shouldBe` 401

  it "lists the pages readable by the account, with their tags, summary and fields" $
    onKiwi $ \_ tokenOf -> do
      r <- get (tokenOf "bob") "/api/pages"
      liftIO $ status r `shouldBe` 200
      liftIO $ lookup "Cache-Control" (WT.simpleHeaders r) `shouldBe` Just "no-store"
      -- SOURCE/UID alone without show
      liftIO $ L.sort (T.lines (body r)) `shouldBe`
        L.sort ["2 pages, the most recently modified first", "s/p", "s/q"]
      -- the fields of show, as in a header, in the order asked
      shownP <- get (tokenOf "bob") "/api/pages?page=s/p&show=title,tags&show=summary,zone"
      liftIO $ T.lines (body shownP) `shouldBe`
        [ "1 page, the most recently modified first", "s/p", "  title: Page", "  tags: a > b, c"
        , "  summary: About p", "" ]
      -- the size of its content, without the header
      sized <- get (tokenOf "bob") "/api/pages?page=s/p&show=content_size"
      liftIO $ T.lines (body sized) `shouldBe`
        [ "1 page, the most recently modified first", "s/p", "  content_size: chars=54 lines=11", "" ]
      badShow <- get (tokenOf "bob") "/api/pages?show=nope"
      liftIO $ status badShow `shouldBe` 400
      badPage <- get (tokenOf "bob") "/api/pages?page=nope"
      liftIO $ status badPage `shouldBe` 400
      tagged <- get (tokenOf "ann") "/api/pages?tag=a&limit=5"
      liftIO $ take 1 (T.lines $ body tagged) `shouldBe` ["1 page, the most recently modified first"]
      -- no path in the lists, even for the admins
      liftIO $ body tagged `shouldSatisfy` (not . T.isInfixOf "path:")
      -- the values of the fields asked, under the pages that have them
      shown <- get (tokenOf "bob") "/api/pages?has=zone&show=zone"
      liftIO $ case T.lines (body shown) of
        [h, q, z, end] -> do
          h `shouldBe` "1 page, the most recently modified first"
          q `shouldBe` "s/q"
          z `shouldBe` "  zone: north"
          end `shouldBe` ""
        other -> expectationFailure (show other)
      limited <- get (tokenOf "ann") "/api/pages?limit=1"
      liftIO $ take 1 (T.lines $ body limited)
        `shouldBe` ["3 pages, the most recently modified first, 1 shown (limit): \
                    \narrow with tags, fields or since, or raise limit"]
      bad <- get (tokenOf "ann") "/api/pages?limit=x"
      liftIO $ status bad `shouldBe` 400

  it "gives the facets of the pages selected, with the number of pages" $
    onKiwi $ \_ tokenOf -> do
      r <- get (tokenOf "bob") "/api/facets"
      liftIO $ T.lines (body r) `shouldBe`
        [ "source s: 2 pages", "tags (pages):", "  a (1)", "  a > b (1)", "  c (2)"
        , "lang: english (2)", "zone (text; the area): north (1)" ]
      -- narrowed by the filters of /api/pages
      tagged <- get (tokenOf "bob") "/api/facets?tag=c&tag=a"
      liftIO $ T.lines (body tagged) `shouldBe`
        [ "source s: 1 page", "tags (pages):", "  a (1)", "  a > b (1)", "  c (1)"
        , "lang: english (1)" ]
      zoned <- get (tokenOf "bob") "/api/facets?m.zone=north"
      liftIO $ take 1 (T.lines $ body zoned) `shouldBe` ["source s: 1 page"]
      none <- get (tokenOf "bob") "/api/facets?tag=nope"
      liftIO $ body none `shouldBe` "no page\n"
      bad <- get (tokenOf "bob") "/api/facets?x=y"
      liftIO $ status bad `shouldBe` 400
      -- only the facets of show
      onlyTags <- get (tokenOf "bob") "/api/facets?show=tags"
      liftIO $ T.lines (body onlyTags) `shouldBe`
        [ "source s: 2 pages", "tags (pages):", "  a (1)", "  a > b (1)", "  c (2)" ]
      onlyZone <- get (tokenOf "bob") "/api/facets?show=zone"
      liftIO $ T.lines (body onlyZone) `shouldBe` [ "source s: 2 pages", "zone (text; the area): north (1)" ]
      badShow <- get (tokenOf "bob") "/api/facets?show=title"
      liftIO $ status badShow `shouldBe` 400

  it "gives the links and backlinks of the pages as fields of the list" $
    withKiwiAccounts' [ ("a.md", "title: A\nuid: a\n\n[b](page:b) [b2](page:b#x) [z](page:z) [s](page:s)\n")
                      , ("b.md", "title: B\nuid: b\ntags: t\n\n[a](page:a)\n")
                      , ("c.md", "title: C\nuid: c\n\nC\n")
                      , ("s.md", "title: S\nuid: s\naccess: nobody\n\nS\n") ] $ \get' -> do
      r <- get' "/api/pages?page=s/a&page=s/b&page=s/c&show=links,backlinks"
      liftIO $ L.sort (drop 1 $ T.lines (body r)) `shouldBe` L.sort
        [ "s/a", "  links: b, s (missing), z (missing)", "  backlinks: b", ""
        , "s/b", "  links: a", "  backlinks: a", ""
        , "s/c", "" ]

  it "gives the related pages as a field of the list, in the sources of the context" $
    withKiwiAccounts' [ ("a.md", "title: A\nuid: a\ntags: cuisine > dessert\n\nA\n")
                      , ("b.md", "title: B\nuid: b\ntags: cuisine > dessert\n\nB\n")
                      , ("c.md", "title: C\nuid: c\ntags: cuisine > plat\n\nC\n")
                      , ("d.md", "title: D\nuid: d\ntags: jardin\n\nD\n")
                      , ("s.md", "title: S\nuid: s\naccess: nobody\ntags: cuisine > dessert\n\nS\n") ] $ \get' -> do
      r <- get' "/api/pages?page=s/a&page=s/d&show=related"
      liftIO $ L.sort (drop 1 $ T.lines (body r)) `shouldBe` L.sort
        [ "s/a", "  related: s/b, s/c", "", "s/d", "" ]

  it "gives the outline of a page too long to be given whole, and its lines on demand" $
    withKiwiAccounts' [ ("big.md", "title: Big\nuid: big\n\n# Start\n\n"
                                    <> concat (replicate 1000 "A line of fifty characters, to make it long.\n")) ] $ \get' -> do
      r <- get' "/api/page-body/s/big"
      liftIO $ T.lines (body r) `shouldSatisfy` \ls -> case ls of
        note : ref : _ -> "this page has " `T.isPrefixOf` note && "from 1 to 1002" `T.isInfixOf` note
                          && "(part whole)" `T.isInfixOf` note
                          && ref == "s/big  Big"
        _ -> False
      whole <- get' "/api/page-body/s/big?part=lines&from=1&to=1002"
      liftIO $ length (T.lines $ body whole) `shouldBe` 1002
      forced <- get' "/api/page-body/s/big?part=whole"
      liftIO $ take 2 (T.lines $ body forced) `shouldBe` ["# Start", ""]
      liftIO $ length (T.lines $ body forced) `shouldBe` 1002
      liftIO $ lookup "ETag" (WT.simpleHeaders r) `shouldSatisfy` maybe False ((== 18) . BS.length)

  it "gives the body of a page, its hash as ETag, and parts of it, and its header apart" $
    onKiwi $ \cd tokenOf -> do
      r <- get (tokenOf "bob") "/api/page-body/s/p"
      file <- liftIO $ TE.decodeUtf8 <$> BS.readFile (cd FP.</> "s" FP.</> "p.md")
      let (rawHeader, fileBody) = Edit.splitFile file
          etag h = Just (BC.pack $ "\"" ++ T.unpack h ++ "\"")
      liftIO $ lookup "ETag" (WT.simpleHeaders r) `shouldBe` etag (Edit.textHash fileBody)
      liftIO $ body r `shouldBe` "# One\n\nHello\n\n## Two\n\nWorld\n\n# Three\n\nEnd [q](page:q)\n"
      liftIO $ lookup "Kiwi-Lines" (WT.simpleHeaders r) `shouldBe` Just "1-11"
      outline <- get (tokenOf "bob") "/api/page-body/s/p?part=outline"
      liftIO $ T.lines (body outline) `shouldSatisfy` \ls ->
        L.isSubsequenceOf [ "s/p  Page", "tags: a > b, c", "summary: About p"
                          , "content_size: chars=54 lines=11"
                          , "backlinks: s/q Other", "sections (lines):"
                          , "  1-8  # One", "  5-8  ## Two", "  9-11  # Three" ] ls
      section <- get (tokenOf "bob") "/api/page-body/s/p?part=section&title=two"
      liftIO $ body section `shouldBe` "## Two\n\nWorld\n\n"
      liftIO $ lookup "Kiwi-Lines" (WT.simpleHeaders section) `shouldBe` Just "5-8"
      numbered <- get (tokenOf "bob") "/api/page-body/s/p?part=lines&from=9&to=20&numbered=yes"
      liftIO $ body numbered `shouldBe` "     9\t# Three\n    10\t\n    11\tEnd [q](page:q)\n"
      whole <- get (tokenOf "bob") "/api/page-body/s/p?numbered=yes"
      liftIO $ take 2 (T.lines $ body whole) `shouldBe` ["     1\t# One", "     2\t"]
      missing <- get (tokenOf "bob") "/api/page-body/s/p?part=section&title=Four"
      liftIO $ status missing `shouldBe` 404
      -- the header: bob has the write right, access is hidden, as in the
      -- editor; the uid is hidden to all
      meta <- get (tokenOf "bob") "/api/page-meta/s/p"
      liftIO $ body meta `shouldBe` "title: Page\nsummary: About p\ntags: a > b, c\n"
      liftIO $ lookup "ETag" (WT.simpleHeaders meta) `shouldBe` etag (Edit.textHash rawHeader)
      metaAnn <- get (tokenOf "ann") "/api/page-meta/s/p"
      liftIO $ body metaAnn `shouldBe` "title: Page\nsummary: About p\ntags: a > b, c\n\
                                       \access: family:w, public\n"
      secret <- get (tokenOf "bob") "/api/page-body/s/secret"
      liftIO $ status secret `shouldBe` 404
      secretMeta <- get (tokenOf "bob") "/api/page-meta/s/secret"
      liftIO $ status secretMeta `shouldBe` 404

  it "reloads a page whose file changed on the disk before it is read" $
    onKiwi $ \cd tokenOf -> do
      let path = cd FP.</> "s" FP.</> "p.md"
      liftIO $ do
        BS.writeFile path "title: Page\nuid: p\naccess: family:w, public\n\n# Changed\n\nNew\n"
        -- another time than the one of the load, whatever the clock
        mt <- D.getModificationTime path
        D.setModificationTime path (Time.addUTCTime 10 mt)
      outline <- get (tokenOf "bob") "/api/page-body/s/p?part=outline"
      liftIO $ T.lines (body outline) `shouldSatisfy` \ls ->
        L.isSubsequenceOf ["content_size: chars=15 lines=3", "  1-3  # Changed"] ls
      -- the other pages see the reload too
      list <- get (tokenOf "bob") "/api/pages?show=summary"
      liftIO $ body list `shouldNotSatisfy` T.isInfixOf "About p"
      liftIO $ D.removeFile path
      gone <- get (tokenOf "bob") "/api/page-body/s/p"
      liftIO $ status gone `shouldBe` 404

  it "gives the folders of a source as a facet, for the admins only" $ onKiwi $ \_ tokenOf -> do
    r <- get (tokenOf "ann") "/api/facets?show=folder"
    liftIO $ T.lines (body r) `shouldBe` ["source s: 3 pages", "folder (pages): . (2), sub (1)"]
    refused <- get (tokenOf "bob") "/api/facets?show=folder"
    liftIO $ status refused `shouldBe` 400
    all' <- get (tokenOf "bob") "/api/facets"
    liftIO $ body all' `shouldSatisfy` (not . T.isInfixOf "folder")

  it "gives the documentation of the API, then the guide of the user, read at each request" $
    onKiwi $ \cd tokenOf -> do
      let guideFile = FP.takeDirectory cd FP.</> "agent-guide.md"
      liftIO $ writeFile guideFile "Be kind\n"
      r <- get (tokenOf "bob") "/api/guide"
      liftIO $ body r `shouldSatisfy` T.isPrefixOf "# Kiwi: the wiki of the user"
      wiki <- get (tokenOf "bob") "/api/guide?topic=wiki"
      liftIO $ body wiki `shouldBe` body r
      liftIO $ body r `shouldSatisfy` T.isSuffixOf "\n\n# Guide of the user\n\nBe kind\n"
      liftIO $ writeFile guideFile "Be brief\n"
      changed <- get (tokenOf "bob") "/api/guide"
      liftIO $ body changed `shouldSatisfy` T.isSuffixOf "\n\n# Guide of the user\n\nBe brief\n"
      -- a file that can no longer be read: the documentation alone
      liftIO $ D.removeFile guideFile
      gone <- get (tokenOf "bob") "/api/guide"
      liftIO $ status gone `shouldBe` 200
      liftIO $ body gone `shouldSatisfy` (not . T.isInfixOf "# Guide of the user")

  it "gives the other topic of the guide: the metadata scripts" $
    onKiwi $ \_ tokenOf -> do
      scripts <- get (tokenOf "bob") "/api/guide?topic=metadata-scripts"
      liftIO $ body scripts `shouldSatisfy` T.isPrefixOf "# Metadata scripts"
      unknown <- get (tokenOf "bob") "/api/guide?topic=nope"
      liftIO $ status unknown `shouldBe` 400

  it "refuses the token of a removed account, or of a changed password" $ do
    let ann = Account "ann" "salt-1" "hash" ["admin"]
    (token, entry) <- Auth.newApiToken ann
    let tokens = M.fromList [entry]
    fmap loginUser (Auth.tokenLogin [ann] tokens token) `shouldBe` Just "ann"
    fmap loginGroups (Auth.tokenLogin [ann { accountGroups = ["x"] }] tokens token)
      `shouldBe` Just ["x"]
    fmap loginUser (Auth.tokenLogin [ann { accountSalt = "salt-2" }] tokens token)
      `shouldBe` Nothing
    fmap loginUser (Auth.tokenLogin [] tokens token) `shouldBe` Nothing

  it "reads the phrases and the excluded words of a query" $ do
    AS.parseQuery "first \"aid  kit\" -baby burns \"open"
      `shouldBe` AS.Query ["first", "aid", "kit", "burns", "open"] ["aid kit", "open"] ["baby"]
    AS.parseQuery " - x" `shouldBe` AS.Query ["-", "x"] [] []

  it "finds the pages of a query among the selected ones, more terms first (findHits)" $ do
    let page uid text = (mkPage ("s", uid) [] ["public"] False 1) { pageTitle = uid, pagePlainText = text }
        docs = [ page "a" "the black cat", page "b" "the cat and the dog sleep"
               , page "c" "a bird", page "d" "a cat that sleeps", page "e" "cat" ]
        db0 = mkPagesDB docs
        db = db0 { searchEngine = SE.insertDocs docs (searchEngine db0) }
        selected = S.fromList [ ("s", u) | u <- ["a", "b", "c", "d"] ]
        found = AS.findHits db selected English (AS.parseQuery "cat sleep -dog unicorn")
    -- e is not selected, b has an excluded word; d has both words
    map (pageUID . AS.hitPage) (AS.foundHits found) `shouldBe` [("s", "d"), ("s", "a")]
    map snd (AS.foundTerms found) `shouldBe` ["cat", "sleep", "unicorn"]
    AS.foundMissing found `shouldBe` ["unicorn"]

  let searchKiwi docs test =
        withKiwiConfig [] [("bob", "secret", ["family"])] docs $ \_ ss app -> do
          accs <- readIORef (accounts ss)
          made <- mapM Auth.newApiToken accs
          _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
          let token = case made of
                (t, _) : _ -> t
                [] -> error "no token"
              search q = do
                r <- WT.srequest $ WT.SRequest
                       (WT.setPath Wai.defaultRequest
                          { Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
                          ("/api/search?q=" <> URI.urlEncode True (TE.encodeUtf8 q))) ""
                return $ T.lines $ TL.toStrict $ TLE.decodeUtf8 $ WT.simpleBody r
          WT.runSession (test search) app

  it "finds a term in half of the pages, whose score is 0" $
    searchKiwi [ ("a.md", "title: A\nuid: a\n\nA link.\n"), ("b.md", "title: B\nuid: b\n\nNothing.\n") ] $
      \search -> do
        r <- search "link"
        let hit = dropWhile (not . T.isPrefixOf "s/a  ") r
        liftIO $ take 4 hit `shouldSatisfy` \ls -> case ls of
          [l, day, tags, size] -> l == "s/a  A  [match 1/1 in content]"
                                       && "  modified: " `T.isPrefixOf` day
                                       && tags == "  tags: untagged"
                                       && size == "  content_size: chars=8 lines=1"
          _ -> False

  it "gives the keywords of the pages, in lower case, computed on the whole wiki" $ do
    let docs = [ ("a.md", "title: Ruby\nuid: a\nlang: en\n\nRails and Rails, the Rails migrations.\n")
               , ("b.md", "title: Soup\nuid: b\nlang: en\n\nA carrot soup, the carrot.\n") ]
    withKiwiConfig [] [("bob", "secret", ["family"])] docs $ \_ ss app -> do
      accs <- readIORef (accounts ss)
      made <- mapM Auth.newApiToken accs
      _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
      let token = case made of
            (t, _) : _ -> t
            [] -> error "no token"
          get' path = do
            r <- WT.srequest $ WT.SRequest
                   (WT.setPath Wai.defaultRequest
                      { Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
                      path) ""
            return $ T.lines $ TL.toStrict $ TLE.decodeUtf8 $ WT.simpleBody r
      flip WT.runSession app $ do
        -- seen once (migrations) or in every page (the): not keywords
        listed <- get' "/api/pages?page=s/a&page=s/b&show=keywords"
        liftIO $ L.sort listed `shouldBe`
          L.sort [ "2 pages, the most recently modified first"
                 , "s/a", "  keywords: rails, ruby", "", "s/b", "  keywords: soup, carrot", "" ]
        found <- get' "/api/search?q=carrot&show=keywords"
        liftIO $ found `shouldSatisfy` elem "  keywords: soup, carrot"
        -- only with show
        plain <- get' "/api/search?q=carrot"
        liftIO $ plain `shouldSatisfy` all (not . T.isPrefixOf "  keywords:")

  it "searches the pages with any of the terms, the best first, with passages" $ do
    let docs = [ ("aid.md", "title: First aid\nuid: aid\ntags: health\n\n# Wounds\n\n\
                            \Clean the wound with water.\n\n## Burns\n\n\
                            \Cool the burn with water for long minutes.\n")
               , ("baby.md", "title: Baby\nuid: baby\n\nA first aid kit for the baby.\n")
               , ("snow.md", "title: Snow\nuid: snow\n\nThe first row of blocks.\n") ]
    withKiwiConfig [] [("bob", "secret", ["family"])] docs $ \_ ss app -> do
      accs <- readIORef (accounts ss)
      made <- mapM Auth.newApiToken accs
      _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
      let token = case made of
            (t, _) : _ -> t
            [] -> error "no token"
          search q = do
            r <- WT.srequest $ WT.SRequest
                   (WT.setPath Wai.defaultRequest
                      { Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
                      ("/api/search?q=" <> URI.urlEncode True (TE.encodeUtf8 q))) ""
            return $ T.lines $ TL.toStrict $ TLE.decodeUtf8 $ WT.simpleBody r
      flip WT.runSession app $ do
        burns <- search "water burns"
        liftIO $ burns `shouldSatisfy` \ls -> case ls of
          h : p : rest -> h == "1 page for water burns (english)" &&
                          p == "s/aid  First aid  [match 2/2 in content]" &&
                          -- the lines of the content, without the header
                          map (T.take 12) (take 1 rest) == ["  modified: "] &&
                          drop 1 rest == [ "  tags: health"
                                         , "  content_size: chars=92 lines=7"
                                         , "  l.3 § Wounds: Clean the wound with water."
                                         , "  l.5: ## Burns"
                                         , "  l.7 § Burns: Cool the burn with water for long minutes."
                                         , "" ]
          _ -> False
        -- the union of the terms, the pages with both first
        aid <- search "first aid"
        liftIO $ take 1 aid `shouldBe` ["3 pages for first aid (english), best first"]
        liftIO $ map (T.take 7) (filter ("s/" `T.isPrefixOf`) aid) `shouldSatisfy` \ps ->
          L.sort (take 2 ps) == ["s/aid  ", "s/baby "] && drop 2 ps == ["s/snow "]
        phrase <- search "\"aid kit\""
        liftIO $ map (T.take 7) (drop 1 phrase) `shouldBe` ["s/baby ", "  modif", "  tags:", "  conte", "  l.1: ", ""]
        excluded <- search "first -baby"
        liftIO $ excluded `shouldSatisfy` \ls -> length (filter ("s/" `T.isPrefixOf`) ls) == 2 &&
                                                 not (any ("s/baby" `T.isPrefixOf`) ls)
        partial <- search "snow burns"
        liftIO $ take 1 partial `shouldBe` ["2 pages for snow burns (english), best first"]
        liftIO $ partial `shouldSatisfy` any (\l -> "s/snow  " `T.isPrefixOf` l &&
                                                    "  [match 1/2 (snow) in title]" `T.isSuffixOf` l)
        -- the words found in no page
        missing <- search "burns volcano"
        liftIO $ take 1 missing `shouldBe` ["1 page for burns volcano (english); not found: volcano"]
        -- the filters of the lists
        tagged <- WT.srequest $ WT.SRequest
                    (WT.setPath Wai.defaultRequest
                       { Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
                       "/api/search?q=first&tag=health") ""
        liftIO $ filter ("s/" `T.isPrefixOf`) (T.lines $ TL.toStrict $ TLE.decodeUtf8 $ WT.simpleBody tagged)
          `shouldSatisfy` \ps -> map (T.take 6) ps == ["s/aid "]

  it "replaces exact passages, each one found once, and gives their new lines" $ do
    Edit.applyEdits [("b\n", "B1\nB2\n"), ("d", "D")] "a\nb\nc\nd\n"
      `shouldBe` Right ("a\nB1\nB2\nc\nD\n", [(2, 3), (5, 5)])
    -- a later edit moves the lines of an earlier one
    Edit.applyEdits [("d", "D"), ("a\n", "")] "a\nb\nc\nd\n"
      `shouldBe` Right ("b\nc\nD\n", [(3, 3), (1, 1)])
    Edit.applyEdits [("x", "y")] "a\n" `shouldSatisfy` either ("not in the page" `L.isInfixOf`) (const False)
    Edit.applyEdits [("a", "y")] "a\na\n"
      `shouldSatisfy` either ("2 times (lines 1, 2)" `L.isInfixOf`) (const False)
    -- at most 10 lines
    Edit.applyEdits [("x", "y")] (T.replicate 13 "x\n")
      `shouldSatisfy` either ("13 times (lines 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, and 3 more)" `L.isInfixOf`)
                             (const False)
    Edit.applyEdits [("", "y")] "a\n" `shouldSatisfy` either (const True) (const False)

  it "names the file of a new page after its title" $ do
    Edit.titleFileName "Premiers soins : brûlures / plaies" `shouldBe` "Premiers soins  brûlures  plaies"
    Edit.titleFileName "  _#Notes~" `shouldBe` "Notes"
    Edit.titleFileName "???" `shouldBe` "page"
    map Edit.validPagePath ["a/b", "b", "../b", "a/.b", "_a/b", "/a", "a/-b", ""]
      `shouldBe` [True, True, False, False, False, False, False, False]

  -- writes, with a token of ann (admin), bob (family: write right on p) and
  -- joe (friends: read only)
  let writePages = [ ("p.md", "title: Page\nuid: p\naccess: family:w, friends\n\nHello\n\nWorld\n") ]
      onWriteKiwi = onWriteKiwiWith []
      onWriteKiwiWith kiwiLines test = withKiwiConfig kiwiLines
                           [ ("ann", "secret", ["admin"]), ("bob", "secret", ["family"])
                           , ("joe", "secret", ["friends"]) ] writePages $ \cd ss app -> do
        accs <- readIORef (accounts ss)
        made <- mapM Auth.newApiToken accs
        _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
        let tokenOf l = case [ t | (a, (t, _)) <- zip accs made, accountId a == l ] of
              t : _ -> t
              [] -> error $ "no token for " ++ T.unpack l
        WT.runSession (test cd tokenOf) app
      send method token headers path b = WT.srequest $ WT.SRequest
        (WT.setPath Wai.defaultRequest
           { Wai.requestMethod = method
           , Wai.requestHeaders = ("Authorization", "Bearer " <> TE.encodeUtf8 token) : headers }
           path)
        (TLE.encodeUtf8 $ TL.fromStrict b)
      fileOf cd name = liftIO $ TE.decodeUtf8 <$> BS.readFile (cd FP.</> "s" FP.</> name)

  it "writes nothing in a read-only source, its pages read as by a reader" $
    onWriteKiwiWith ["[source s]", "read-only: yes"] $ \cd tokenOf -> do
      bytes <- liftIO $ BS.readFile (cd FP.</> "s" FP.</> "p.md")
      let (rawHeader, fileBody) = Edit.splitFile (TE.decodeUtf8 bytes)
      put <- send "PUT" (tokenOf "ann") [("If-Match", TE.encodeUtf8 $ Edit.textHash fileBody)]
               "/api/page-body/s/p" "Bye\n"
      liftIO $ status put `shouldBe` 403
      putMeta <- send "PUT" (tokenOf "ann") [("If-Match", TE.encodeUtf8 $ Edit.textHash rawHeader)]
                   "/api/page-meta/s/p" "title: New\n"
      liftIO $ status putMeta `shouldBe` 403
      patch <- send "PATCH" (tokenOf "bob") [] "/api/page-body/s/p"
                 "{\"edits\": [{\"old\": \"World\", \"new\": \"Earth\"}]}"
      liftIO $ status patch `shouldBe` 403
      created <- send "POST" (tokenOf "ann") [] "/api/pages/s" "{\"meta\": \"title: Burns\", \"body\": \"Cool it.\"}"
      liftIO $ status created `shouldBe` 403
      script <- send "POST" (tokenOf "ann") [] "/api/metadata" "pages s/p\nmeta zone set here\n"
      liftIO $ status script `shouldBe` 403
      -- the admin reads the header without the keys of the admin right
      page <- send "GET" (tokenOf "ann") [] "/api/page-meta/s/p" ""
      liftIO $ status page `shouldBe` 200
      liftIO $ body page `shouldSatisfy` (not . T.isInfixOf "access:")
      fileOf cd "p.md" >>= liftIO . (`shouldBe` TE.decodeUtf8 bytes)
      liftIO $ D.listDirectory (cd FP.</> "s") >>= (`shouldMatchList` [".git", "p.md"])

  it "replaces the header or the body of a page with the hash it was read with" $
    onWriteKiwi $ \cd tokenOf -> do
      file0 <- fileOf cd "p.md"
      let hashOf part = TE.encodeUtf8 . Edit.textHash . part . Edit.splitFile
          bodyHash = hashOf snd file0
          metaHash = hashOf fst file0
      -- the body
      noMatch <- send "PUT" (tokenOf "bob") [] "/api/page-body/s/p" "Bye\n"
      liftIO $ status noMatch `shouldBe` 428
      -- the hash of the header is not the one of the body
      wrong <- send "PUT" (tokenOf "bob") [("If-Match", metaHash)] "/api/page-body/s/p" "Bye\n"
      liftIO $ status wrong `shouldBe` 412
      readOnly <- send "PUT" (tokenOf "joe") [("If-Match", bodyHash)] "/api/page-body/s/p" "Bye\n"
      liftIO $ status readOnly `shouldBe` 403
      ok <- send "PUT" (tokenOf "bob") [("If-Match", "\"" <> bodyHash <> "\"")] "/api/page-body/s/p"
              "Bye\n\ntitle: not a header"
      liftIO $ status ok `shouldBe` 200
      file1 <- fileOf cd "p.md"
      -- the header as written, the body with a line end
      liftIO $ file1 `shouldBe` "title: Page\nuid: p\naccess: family:w, friends\n\nBye\n\ntitle: not a header\n"
      liftIO $ T.lines (body ok) `shouldBe` ["saved s/p", "hash: " <> TE.decodeUtf8 (hashOf snd file1)]
      -- the hash of the header did not change: the header is written with it
      noMetaMatch <- send "PUT" (tokenOf "bob") [] "/api/page-meta/s/p" "title: New\n"
      liftIO $ status noMetaMatch `shouldBe` 428
      blank <- send "PUT" (tokenOf "bob") [("If-Match", metaHash)] "/api/page-meta/s/p" "title: New\n\nzone: x\n"
      liftIO $ status blank `shouldBe` 400
      okMeta <- send "PUT" (tokenOf "bob") [("If-Match", metaHash)] "/api/page-meta/s/p"
                  "\ntitle: New\naccess: public\narchive: yes\n\n"
      liftIO $ status okMeta `shouldBe` 200
      liftIO $ T.lines (body okMeta) `shouldSatisfy` \ls ->
        take 1 ls == ["saved s/p"] && "ignored keys (not allowed): access" `elem` ls
      -- the uid and the access are kept, archive is changed by the write right
      file2 <- fileOf cd "p.md"
      liftIO $ file2 `shouldBe` "title: New\nuid: p\naccess: family:w, friends\narchive: yes\n\n\
                                \Bye\n\ntitle: not a header\n"
      staleMeta <- send "PUT" (tokenOf "bob") [("If-Match", metaHash)] "/api/page-meta/s/p" "title: Again\n"
      liftIO $ status staleMeta `shouldBe` 412
      -- the body did not change: its hash is still the same
      again <- send "PUT" (tokenOf "bob") [("If-Match", hashOf snd file1)] "/api/page-body/s/p" "Again\n"
      liftIO $ status again `shouldBe` 200
      -- the index is up to date
      r <- get (tokenOf "bob") "/api/pages?show=title&archive=yes"
      liftIO $ T.lines (body r) `shouldSatisfy` elem "  title: New"

  it "replaces exact passages of the body of a page" $ onWriteKiwi $ \cd tokenOf -> do
    let patchWith edits = send "PATCH" (tokenOf "bob") [] "/api/page-body/s/p" edits
    missing <- patchWith "{\"edits\": [{\"old\": \"Hullo\", \"new\": \"Hi\"}]}"
    liftIO $ status missing `shouldBe` 409
    bad <- patchWith "{\"old\": \"Hello\"}"
    liftIO $ status bad `shouldBe` 400
    ok <- patchWith "{\"edits\": [{\"old\": \"Hello\\n\", \"new\": \"Hello\\n\\nNew line\\n\"}]}"
    liftIO $ status ok `shouldBe` 200
    -- the lines of the body: Hello is line 1
    liftIO $ T.lines (body ok) `shouldSatisfy` elem "lines: 1-3"
    file <- fileOf cd "p.md"
    liftIO $ file `shouldBe` "title: Page\nuid: p\naccess: family:w, friends\n\nHello\n\nNew line\n\nWorld\n"
    liftIO $ T.lines (body ok) `shouldSatisfy` elem ("hash: " <> Edit.textHash (snd $ Edit.splitFile file))
    -- the header is not in the text edited
    inHeader <- patchWith "{\"edits\": [{\"old\": \"title: Page\", \"new\": \"title: Page 2\"}]}"
    liftIO $ status inHeader `shouldBe` 409

  it "edits the lines of the body of a page, with the hash it was read with" $
    onWriteKiwi $ \cd tokenOf -> do
      file0 <- fileOf cd "p.md"
      let hash = TE.encodeUtf8 $ Edit.textHash $ snd $ Edit.splitFile file0
          patchWith headers = send "PATCH" (tokenOf "bob") headers "/api/page-body/s/p"
          edits = "{\"lines\": [{\"from\": 1, \"new\": \"Hi\"}, {\"after\": 3, \"new\": \"\\nEnd\"}, \
                  \{\"from\": 3, \"move_after\": 0}]}"
      noMatch <- patchWith [] edits
      liftIO $ status noMatch `shouldBe` 428
      stale <- patchWith [("If-Match", "0000")] edits
      liftIO $ status stale `shouldBe` 412
      bad <- patchWith [("If-Match", hash)] "{\"lines\": [{\"after\": 1}]}"
      liftIO $ status bad `shouldBe` 400
      liftIO $ body bad `shouldSatisfy` T.isInfixOf "edit 1: expected"
      both <- patchWith [("If-Match", hash)] "{\"lines\": [], \"edits\": []}"
      liftIO $ status both `shouldBe` 400
      outside <- patchWith [("If-Match", hash)] "{\"lines\": [{\"from\": 2, \"to\": 9, \"new\": \"\"}]}"
      liftIO $ status outside `shouldBe` 400
      liftIO $ body outside `shouldSatisfy` T.isInfixOf "from 1 to 3"
      -- the body was Hello, blank, World; Hi and World both go after line
      -- 0, in the order of the list
      ok <- patchWith [("If-Match", hash)] edits
      liftIO $ status ok `shouldBe` 200
      file1 <- fileOf cd "p.md"
      liftIO $ file1 `shouldBe` "title: Page\nuid: p\naccess: family:w, friends\n\nHi\nWorld\n\n\nEnd\n"
      liftIO $ T.lines (body ok) `shouldBe`
        [ "saved s/p", "hash: " <> Edit.textHash (snd $ Edit.splitFile file1)
        , "edit 1: lines 1-1 (1-1 before)", "     2\tWorld"
        , "edit 2: inserted lines 4-5 (after line 3 before)", "     3"
        , "edit 3: moved to lines 2-2 (3-3 before)", "     1\tHi", "     3" ]

  it "creates a page with a new uid, named after its title, in INBOX without similar pages" $
   onWriteKiwi $ \cd tokenOf -> do
    -- the default access of the pages is public (read only): bob can not
    -- write a page of this access, the admin can
    let page meta b = "{\"meta\": \"" <> meta <> "\", \"body\": \"" <> b <> "\"}"
    refused <- send "POST" (tokenOf "bob") [] "/api/pages/s" (page "title: Burns" "Cool it.\\n")
    liftIO $ status refused `shouldBe` 403
    noSource <- send "POST" (tokenOf "ann") [] "/api/pages/nope" (page "title: Burns" "Cool it.\\n")
    liftIO $ status noSource `shouldBe` 400
    notJson <- send "POST" (tokenOf "ann") [] "/api/pages/s" "title: Burns\n\nCool it.\n"
    liftIO $ status notJson `shouldBe` 400
    blank <- send "POST" (tokenOf "ann") [] "/api/pages/s" (page "title: Burns\\n\\nzone: x" "Cool it.\\n")
    liftIO $ status blank `shouldBe` 400
    first' <- send "POST" (tokenOf "ann") [] "/api/pages/s" (page "title: Burns\\nuid: mine\\n" "Cool it.\\n")
    liftIO $ status first' `shouldBe` 201
    second <- send "POST" (tokenOf "ann") [] "/api/pages/s" (page "title: Burns" "Again.\\n")
    liftIO $ T.lines (body second) `shouldSatisfy` elem "path: INBOX/Burns (2).md"
    file <- fileOf cd "INBOX/Burns.md"
    liftIO $ case T.lines file of
      ["title: Burns", u, "", "Cool it."] -> do
        u `shouldSatisfy` T.isPrefixOf "uid: "
        u `shouldNotBe` "uid: mine"
        T.lines (body first') `shouldSatisfy` elem ("created s/" <> T.drop 5 u)
        T.lines (body first') `shouldSatisfy` L.isSubsequenceOf
          [ "meta_hash: " <> Edit.textHash (fst $ Edit.splitFile file)
          , "body_hash: " <> Edit.textHash "Cool it.\n", "content_size: chars=9 lines=1" ]
      other -> expectationFailure $ show other
    -- bob gets the page when it gives him the write right; a path is not
    -- read
    byBob <- send "POST" (tokenOf "ann") [] "/api/pages/s?path=notes/first"
               (page "title: Notes\\naccess: family:w" "N\\n")
    liftIO $ status byBob `shouldBe` 201
    notes <- liftIO $ D.doesFileExist (cd FP.</> "s" FP.</> "INBOX" FP.</> "Notes.md")
    liftIO $ notes `shouldBe` True

  it "commits a page created or changed by the API, with the account as author" $ withGit $
    onWriteKiwi $ \cd tokenOf -> do
      let repo = cd FP.</> "s"
      liftIO $ do
        git repo ["add", "."]
        git repo ["commit", "-q", "-m", "init"]
      created <- send "POST" (tokenOf "ann") [] "/api/pages/s"
                   "{\"meta\": \"title: Burns\", \"body\": \"Cool it.\\n\"}"
      liftIO $ status created `shouldBe` 201
      _ <- send "PATCH" (tokenOf "bob") [] "/api/page-body/s/p?message=Earth%20is%20better"
             "{\"edits\": [{\"old\": \"World\", \"new\": \"Earth\"}]}"
      lastMessage <- liftIO $ gitOut repo ["log", "-1", "--format=%B"]
      liftIO $ lastMessage `shouldBe` "Edit s:p (kiwi kiwi)\n\nEarth is better\n\n"
      logs <- liftIO $ gitOut repo ["log", "--format=%an|%s"]
      liftIO $ take 2 (lines logs) `shouldSatisfy` \ls -> case ls of
        [edit, create] -> edit == "bob via Kiwi|Edit s:p (kiwi kiwi)" &&
                          "ann via Kiwi|Create s:" `L.isPrefixOf` create
        _ -> False

  it "applies a metadata script to the pages of its pages lines, all or nothing" $
    withKiwiConfig [] [("ann", "secret", ["admin"]), ("bob", "secret", ["family"])]
      [ ("a.md", "title: A\nuid: a\ntags: cuisine > matériel, x\naccess: family:w\n\nA\n")
      , ("b.md", "title: B\nuid: b\ntags: cuisine > matériel > poêle\naccess: family:w\n\nB\n")
      , ("c.md", "title: C\nuid: c\ntags: cuisine > matériel\naccess: family\n\nC\n") ] $ \cd ss app -> do
      accs <- readIORef (accounts ss)
      made <- mapM Auth.newApiToken accs
      _ <- Auth.dumpTokens (M.fromList $ map snd made) (Auth.tokensFile $ kiwiDir ss)
      let tokenOf l = case [ t | (a, (t, _)) <- zip accs made, accountId a == l ] of
            t : _ -> t
            [] -> error $ "no token for " ++ T.unpack l
          script' path token s = WT.srequest $ WT.SRequest
            (WT.setPath Wai.defaultRequest
               { Wai.requestMethod = "POST"
               , Wai.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 token)] }
               path)
            (TLE.encodeUtf8 $ TL.fromStrict s)
          script = script' "/api/metadata"
          fileOf' name = TE.decodeUtf8 <$> BS.readFile (cd FP.</> "s" FP.</> name)
      flip WT.runSession app $ do
        -- a typo stops everything, with the close tags
        typo <- script (tokenOf "bob") "pages s/*\nmeta tags move \"cuisine > matériel\" \"matériel > cuisine\"\n\
                                       \meta tags delete \"x > matériel\"\n"
        liftIO $ status typo `shouldBe` 400
        liftIO $ body typo `shouldSatisfy` T.isInfixOf "line 3"
        liftIO $ body typo `shouldSatisfy` T.isInfixOf "tags close to it: cuisine > matériel"
        a0 <- liftIO $ fileOf' "a.md"
        liftIO $ a0 `shouldSatisfy` T.isInfixOf "cuisine > matériel"
        -- bob can not write c, nor read a source t
        refused <- script (tokenOf "bob") "pages s/c\nmeta summary set Cuisine\n"
        liftIO $ status refused `shouldBe` 403
        unknown <- script (tokenOf "bob") "pages t/*\nmeta tags delete x\n"
        liftIO $ status unknown `shouldBe` 400
        liftIO $ body unknown `shouldSatisfy` T.isInfixOf "no source t; sources: s"
        missing <- script (tokenOf "bob") "pages s/zz\nmeta tags delete x\n"
        liftIO $ body missing `shouldSatisfy` T.isInfixOf "line 1: no page s/zz"
        syntax <- script (tokenOf "bob") "pages *\nmeta tags move x\n"
        liftIO $ status syntax `shouldBe` 400
        -- the check writes nothing, and lists the pages
        let ok' = "pages s/*\nmeta tags move \"cuisine > matériel\" \"matériel > cuisine\"\n\
                  \pages s/a\nmeta tags remove x\nmeta summary set \"About A\"\n"
        -- the check runs on the pages that bob can read, c marked
        checked <- script' "/api/metadata?check=yes" (tokenOf "bob") ok'
        liftIO $ status checked `shouldBe` 200
        liftIO $ T.lines (body checked) `shouldBe`
          [ "check only, nothing written: 3 pages would change"
          , "1 of them read only for this account: an account that can change them must apply the script"
          , "line 2: meta tags move \"cuisine > matériel\" \"matériel > cuisine\": 3 pages"
          , "  s/a A", "  s/b B", "  s/c C (read only)"
          , "line 4: meta tags remove x: 1 page", "  s/a A"
          , "line 5: meta summary set \"About A\": 1 page", "  s/a A" ]
        namedRO <- script' "/api/metadata?check=yes" (tokenOf "bob") "pages s/c\nmeta summary set Cuisine\n"
        liftIO $ status namedRO `shouldBe` 200
        liftIO $ T.lines (body namedRO) `shouldSatisfy` elem "  s/c C (read only)"
        a1 <- liftIO $ fileOf' "a.md"
        liftIO $ a1 `shouldBe` a0
        -- c, which bob can not write, is left out of s/*
        ok <- script (tokenOf "bob") ok'
        liftIO $ status ok `shouldBe` 200
        liftIO $ T.lines (body ok) `shouldBe`
          [ "2 pages changed"
          , "line 2: meta tags move \"cuisine > matériel\" \"matériel > cuisine\": 2 pages"
          , "line 4: meta tags remove x: 1 page"
          , "line 5: meta summary set \"About A\": 1 page" ]
        a <- liftIO $ fileOf' "a.md"
        liftIO $ a `shouldBe` "title: A\nsummary: About A\nuid: a\ntags: matériel > cuisine\n\
                              \access: family:w\n\nA\n"
        b <- liftIO $ fileOf' "b.md"
        liftIO $ b `shouldSatisfy` T.isInfixOf "tags: matériel > cuisine > poêle\n"
        c <- liftIO $ fileOf' "c.md"
        liftIO $ c `shouldSatisfy` T.isInfixOf "tags: cuisine > matériel\n"
        -- the index follows
        r <- get (tokenOf "bob") "/api/pages?tag=mat%C3%A9riel"
        liftIO $ take 1 (T.lines $ body r) `shouldBe` ["2 pages, the most recently modified first"]
        -- the syntax, for the agents
        guide <- get (tokenOf "bob") "/api/guide?topic=metadata-scripts"
        liftIO $ body guide `shouldSatisfy` T.isInfixOf "# Metadata scripts"
