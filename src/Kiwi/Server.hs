module Kiwi.Server
    ( kiwiServer
    , Listener
    , openListeners
    , closeListeners
    , securityHeaders  -- exported for tests
    , initServerState  -- exported for tests
    , kiwiApp          -- exported for tests
    , reloadKiwi       -- exported for tests
    ) where


import           Control.Concurrent.Async (mapConcurrently_)
import           Control.Concurrent.QSem (newQSem)
import           Control.Concurrent.MVar (newMVar, withMVar)
import           Control.Exception (IOException, SomeException, bracketOnError, try)
import           Control.Monad (mfilter, when)
import           Control.Monad.Reader
import           Data.IORef (newIORef, readIORef)
import           Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import qualified Data.List as L
import qualified Data.Text as T
import           GHC.IO.Exception (IOException (ioe_description))
import qualified Network.HTTP.Types as Net
import qualified Network.Socket as S
import qualified Network.Wai as Wai
import           Data.Version (showVersion)
import           Network.Wai.Handler.Warp (runSettingsSocket)
import           Network.Wai.Middleware.AddHeaders (addHeaders)
import           Network.Wai.Middleware.Gzip (gzip, defaultGzipSettings)
import           Network.Wai.Middleware.RequestLogger (DetailedSettings (..), OutputFormat (..),
                                                       RequestLoggerSettings (..),
                                                       defaultDetailedSettings,
                                                       defaultRequestLoggerSettings,
                                                       mkRequestLogger)
import qualified System.Directory as D
import           System.Exit (exitFailure)
import qualified System.FilePath as FP
import           Text.Printf (printf)
import           Web.Scotty.Trans

import           Kiwi.Auth (loadAccounts, loadSessions, refusedLinesWarning, reloadAccountsIO)
import qualified Kiwi.Auth as Auth
import qualified Kiwi.ConfigFile as Conf
import           Kiwi.Api
import           Kiwi.Controller
import           Kiwi.Request (ifAdmin, serveError, serveNotFound, withContext, withETag, withLogin)
import qualified Kiwi.Log as L
import qualified Kiwi.PagesDB as DB
import           Kiwi.Theme (serveTheme)
import           Kiwi.Types
import           Kiwi.Utils (timeIO)
import qualified Kiwi.Utils as U
import           Paths_kiwi (version)


-- | A socket that listens, with its address
type Listener = (S.SockAddr, S.Socket)

-- | Opens the sockets of a kiwi, before its pages are loaded, so that an
-- address in use stops kiwi before it writes anything: one by address of
-- @bind@ (a name may give several, @localhost@: @127.0.0.1@ and @::1@),
-- the IPv4 one of all the interfaces without it. Left: the error, the
-- sockets already opened are closed.
openListeners :: Conf.KiwiConfig -> IO (Either String [Listener])
openListeners c = do
  addrsE <- try $ S.getAddrInfo (Just hints) (Conf.bind c) (Just $ show $ Conf.port c)
  case addrsE of
    Left (e :: IOException) -> return $ Left $
      "unable to find the address " ++ maybe "" show (Conf.bind c) ++ ": " ++ ioe_description e
    Right addrs ->
      let addrs' = L.nubBy (\a b -> S.addrAddress a == S.addrAddress b) addrs
          -- an IPv6 address of all the interfaces would take the IPv4 ones too
          v6Only = any ((== S.AF_INET) . S.addrFamily) addrs'
      in openAll v6Only [] addrs'
  where
    hints = S.defaultHints
      { S.addrFlags = [S.AI_PASSIVE, S.AI_NUMERICSERV, S.AI_ADDRCONFIG]
      , S.addrSocketType = S.Stream
        -- without bind, IPv4 only, as before (Warp's default)
      , S.addrFamily = maybe S.AF_INET (const S.AF_UNSPEC) (Conf.bind c) }
    openAll _ opened [] = return $ Right $ reverse opened
    openAll v6Only opened (a : as) = do
      r <- try $ openListener v6Only a
      case r of
        Right l -> openAll v6Only (l : opened) as
        Left (e :: IOException) -> do
          closeListeners opened
          return $ Left $ "unable to listen on " ++ show (S.addrAddress a) ++ ": " ++ ioe_description e
    openListener v6Only a = bracketOnError (S.openSocket a) S.close $ \sock -> do
      S.withFdSocket sock S.setCloseOnExecIfNeeded
      S.setSocketOption sock S.ReuseAddr 1
      when (S.addrFamily a == S.AF_INET6 && v6Only) $ S.setSocketOption sock S.IPv6Only 1
      S.bind sock (S.addrAddress a)
      S.listen sock S.maxListenQueue
      return (S.addrAddress a, sock)

closeListeners :: [Listener] -> IO ()
closeListeners = mapM_ (S.close . snd)


-- | Serves a kiwi on its sockets (see 'openListeners'). Once its pages are
-- loaded, the action that reloads it (see 'reloadKiwi') is given to the
-- last argument, for the reload signal. Each step is logged once done:
-- start, pages loaded, listening (and the keywords, see
-- 'DB.updatePagesDB').
kiwiServer :: FP.FilePath -> Conf.KiwiConfig -> [Listener] -> L.LogLevel -> (IO () -> IO ()) -> IO ()
kiwiServer cfp c listeners logLevel onReload = do
  let logger' = L.mkLogger logLevel (Conf.name c)
  logger' L.Info $ T.pack $ "Kiwi " ++ showVersion version ++ " starting"
  (ss, t) <- timeIO $ initServerState cfp c logger'
  onReload $ reloadKiwi ss
  nb <- DB.pagesCount <$> readIORef (pagesDB ss)
  logger' L.Info $ T.pack $ concat [ nb, " pages loaded in ", printf "%.2f" t, "s" ]
  -- HTTP requests are only logged in debug mode
  requestLogger <- mkRequestLogger defaultRequestLoggerSettings
    { outputFormat = DetailedWithSettings defaultDetailedSettings
        { useColors = False
        , mModifyParams = Just hidePassword } }
  api <- apiApp ss
  app <- scottyAppT defaultOptions { verbose = 0 } (runIn ss) $ do
    when (logLevel == L.Debug) $ middleware requestLogger
    kiwiRoute ss api
  -- the sockets were opened before the load: the requests waiting since
  -- are now answered
  logger' L.Info $ T.pack $ "listening on " ++ L.intercalate ", " (map (show . fst) listeners)
  mapConcurrently_ (\(_, sock) -> runSettingsSocket (settings defaultOptions) sock app) listeners
  where
    -- the login password is never logged (nor the raw request body, which
    -- is not displayed when params are modified)
    hidePassword ("password", _) = Just ("password", "***")
    hidePassword p = Just p


-- | The application of a kiwi, as served by 'kiwiServer' (without the
-- requests logger of the debug mode)
kiwiApp :: ServerState -> IO Wai.Application
kiwiApp ss = do
  api <- apiApp ss
  scottyAppT defaultOptions { verbose = 0 } (runIn ss) (kiwiRoute ss api)

-- | An action of the server, with its state
runIn :: ServerState -> ServerM a -> IO a
runIn ss m = runReaderT (runServerM m) ss

-- | The page of the path of the request (":source/:uid")
pageInPath :: ActM PageUID
pageInPath = (,) <$> pathParam "source" <*> pathParam "uid"


-- | The routes of a kiwi, given the application of its API (see 'apiApp')
kiwiRoute :: ServerState -> Wai.Application -> WebM ()
kiwiRoute ss api = do
  -- the first middleware is the outer one: all the responses have the headers
  middleware securityHeaders
  -- compressed responses, for the clients that accept them: text types, and
  -- not the files of the sources
  middleware $ gzip defaultGzipSettings
  -- exceptions of the actions (redirections are not exceptions for it)
  defaultHandler $ Handler $ withLogin . serveError
  get "/" $ redirect "/browse"
  get "/page/:source/:uid" $ do
    uid <- pageInPath
    withLogin $ withContext $ withETag $ servePage uid
  get "/browse" $ withLogin $ withContext $ withETag $ queryParams >>= serveBrowseAll
  get "/search" $ withLogin $ withContext $ withETag $ do
    -- without query, the search form is displayed
    query <- queryParamMaybe "query"
    serveSearch $ fromMaybe "" query
  -- in the archive mode, but not in the sources context
  get "/metadata" $ withLogin $ withContext $ withETag serveMetadata
  get "/metadata-editor" $ withLogin $ withContext serveMetadataEditor
  post "/metadata-editor" $ withLogin $ withContext serveMetaScript
  get "/doctor" $ withLogin $ withContext $ withETag serveDoctor
  -- documentation, out of the navigation context
  get "/readme" $ withLogin serveReadme
  get "/commonmark" $ withLogin serveCommonMark
  post "/reload" $ ifAdmin $ do
    liftIO $ reloadKiwi ss
    html ""
  -- without editor, the edition is disabled: the route does not exist
  post "/edit-page" $ case editorCommand ss of
    Nothing -> serveNotFound
    Just ed -> ifAdmin $ do
      source <- formParam "page-source"
      pId <- formParam "page-id"
      serveEditPage ed (source, pId)
  -- edition of the pages in the browser, with the write right
  get "/edit/:source/:uid" $ withLogin $ do
    uid <- pageInPath
    line <- queryParamMaybe "line"
    serveEditor uid line
  post "/save-page" $ withLogin $ do
    uid <- pageParams
    meta <- textParam "meta"
    metaHash <- formParam "meta-hash"
    content <- textParam "body"
    bodyHash <- formParam "body-hash"
    message <- formParamMaybe "message"
    serveSavePage uid (meta, metaHash) (content, bodyHash) message
  post "/preview" $ withLogin $ do
    uid <- pageParams
    textParam "body" >>= servePreview uid
  -- deletion of a page in the browser, with the admin right on it
  get "/delete/:source/:uid" $ withLogin $ pageInPath >>= serveDeletePage
  post "/delete-page" $ withLogin $ do
    source <- formParam "source"
    pId <- formParam "id"
    hash <- formParam "hash"
    message <- formParamMaybe "message"
    filesToo <- (== Just ("yes" :: T.Text)) <$> formParamMaybe "delete-files"
    fileUids <- map snd . filter ((== "file") . fst) <$> formParams
    serveDeleteRequest (source, pId) hash message filesToo fileUids
  -- the files sent by the editor of a page (its uid, none for a new page),
  -- in the folder of the page, and their deletion (see 'serveNewFile')
  post "/new-file/:source" $ withLogin $ do
    source <- pathParam "source"
    page <- pageQuery
    name <- queryParam "name"
    serveNewFile source page name
  post "/delete-file/:source/:uid" $ withLogin $ do
    (source, uid) <- pageInPath
    page <- pageQuery
    serveDeleteFile source uid page
  -- creation of a page in the browser, in a source where the user can write
  get "/new" $ withLogin serveNewPageSources
  get "/new/:source" $ withLogin $ pathParam "source" >>= serveNewPage
  post "/create-page" $ withLogin $ do
    source <- formParam "source"
    meta <- textParam "meta"
    content <- textParam "body"
    -- the folder and the name of an admin; empty: INBOX and the title; the
    -- folder "/": the top of the source ("")
    folderM <- pathPart (T.dropAround (== '/')) "folder"
    nameM <- pathPart id "name"
    message <- formParamMaybe "message"
    serveCreatePage source folderM nameM message meta content
  -- the folder that kiwi would choose for a new page (Auto button of an admin)
  post "/suggest-path" $ withLogin $ do
    source <- formParam "source"
    meta <- textParam "meta"
    content <- textParam "body"
    serveSuggestPath source meta content
  get  "/login" $ withLogin serveLogin
  post "/login" logUserIn
  post "/logout" logUserOut

  -- the API, with a token (see "Kiwi.Api"), and the MCP of the agents
  apiRoute
  post "/mcp" $ withToken (serveMcp api)
  get "/mcp" mcpMethodNotAllowed
  delete "/mcp" mcpMethodNotAllowed

  middleware serveTheme

  -- the files of the sources linked by the pages, by uid (see 'serveFile')
  get "/file/:source/:uid" $ do
    (source, uid) <- pageInPath
    withLogin $ serveFile source uid

  notFound $ withLogin serveNotFound

  where
    -- the page of the editor
    pageParams = do
      source <- formParam "source"
      -- empty for a new page (see 'servePreview')
      pId <- fromMaybe "" <$> formParamMaybe "id"
      return (source, pId)
    -- the page of the editor that sends a file, none (or empty) for a new page
    pageQuery = mfilter (not . T.null) <$> queryParamMaybe "page"
    -- browsers send the text of a textarea with CRLF line endings
    textParam name = U.lfOnly <$> formParam name
    -- a part of the path of a new page, cleaned once trimmed, Nothing when
    -- empty before
    pathPart clean name =
      fmap (T.unpack . clean) . mfilter (not . T.null) . fmap T.strip <$> formParamMaybe name


-- | The routes of the API (see "Kiwi.Api")
apiRoute :: WebM ()
apiRoute = do
  get "/api/pages" $ withToken apiPages
  get "/api/facets" $ withToken apiFacets
  get "/api/page-body/:source/:uid" $ pageRoute apiPageBody
  get "/api/page-meta/:source/:uid" $ pageRoute apiPageMeta
  get "/api/guide" $ withToken apiGuide
  get "/api/search" $ withToken apiSearch
  put "/api/page-body/:source/:uid" $ pageRoute apiPutPageBody
  put "/api/page-meta/:source/:uid" $ pageRoute apiPutPageMeta
  patch "/api/page-body/:source/:uid" $ pageRoute apiPatchPageBody
  post "/api/pages/:source" $ do
    source <- pathParam "source"
    withToken $ apiCreatePage source
  post "/api/metadata" $ withToken apiMetadata
  where
    pageRoute handler = do
      (source, uid) <- pageInPath
      withToken $ handler source uid

-- | The API alone, as an application, for the tools of the MCP (see
-- 'serveMcp')
apiApp :: ServerState -> IO Wai.Application
apiApp ss = scottyAppT defaultOptions { verbose = 0 } (runIn ss)
                       (defaultHandler (Handler $ withLogin . serveError) >> apiRoute)

-- | GET and DELETE /mcp: no stream from the server, no session
mcpMethodNotAllowed :: ActM ()
mcpMethodNotAllowed = do
  status Net.status405
  setHeader "Allow" "POST"


-- | Security headers of all the responses (pages, theme, images and files of
-- the sources, errors): only the scripts of kiwi run (not those of the raw
-- HTML of the pages, nor those of the HTML files of the sources), no plugin,
-- no other base URL, no framing by other sites, no MIME type sniffing
securityHeaders :: Wai.Middleware
securityHeaders = addHeaders
  [ ( "Content-Security-Policy"
    , "script-src 'self'; object-src 'none'; base-uri 'self'; frame-ancestors 'self'" )
  , ("X-Content-Type-Options", "nosniff") ]


-- | Reads the accounts file again, and reloads the pages: for the reload
-- button of the admins, and for the reload signal (kiwi reload). A failure
-- is logged, and leaves the kiwi as it was.
reloadKiwi :: ServerState -> IO ()
reloadKiwi ss = do
  r <- try $ reloadAccountsIO ss >> updateDB ss
  case r of
    Right () -> return ()
    Left e -> logger ss L.Error $ T.pack $ "reload failed: " ++ show (e :: SomeException)


-- | Reloads are serialized by pagesDBLock, so that two concurrent reloads
-- can not overwrite each other. Readers are never blocked.
updateDB :: ServerState -> IO ()
updateDB ss = withMVar (pagesDBLock ss) $ \_ -> DB.reloadPages ss


initServerState :: FP.FilePath -> Conf.KiwiConfig -> L.Logger -> IO ServerState
initServerState cfp conf logger' = do
  cfp' <- D.makeAbsolute cfp
  let kiwiDir' = FP.takeDirectory cfp'
  let contentDir' = FP.combine kiwiDir' (Conf.contentDir conf)
  let accountsFile = Auth.accountsFile kiwiDir'
  accountsE <- try $ loadAccounts accountsFile
  accounts' <- case accountsE of
    Right (accs, refused) -> do
      mapM_ (logger' L.Warn . T.pack) $ refusedLinesWarning accountsFile refused
      return accs
    Left e -> do
      logger' L.Error $ T.pack $ concat
        [ "unable to read the accounts file ", accountsFile, ": ", show (e :: IOException) ]
      exitFailure
  accR <- newIORef accounts'
  accLock <- newMVar ()
  sem <- newQSem 3
  sess <- loadSessions $ Auth.sessionsFile kiwiDir'
  sessM <- newMVar sess
  db <- DB.updatePagesDB logger' contentDir'
          (DB.emptyPagesDB (Conf.defaultMeta conf)
                           (Conf.customMetaConfig conf)
                           (Conf.sourcesConfig conf))
  DB.warmUpSearchEngine (searchEngine db)
  dbR <- newIORef db
  dbLock <- newMVar ()
  etags' <- newMVar M.empty
  return $ ServerState {
      kiwiName   = Conf.name conf
    , contentDir = contentDir'
    , kiwiDir    = kiwiDir'
    , editorCommand = Conf.editor conf
    , uiLang       = Conf.uiLang conf
    , kiwiPort     = Conf.port conf
    , accounts     = accR
    , accountsLock = accLock
    , loginSem     = sem
    , sessions     = sessM
    , requestState = RequestState Nothing noContext
    , pagesDB      = dbR
    , pagesDBLock  = dbLock
    , etags        = etags'
    , tocSetting   = Conf.toc conf
    , secureCookie = Conf.secureCookie conf
    , agentGuide   = Conf.agentGuideFile cfp' conf
    , maxUploadSize = Conf.maxUploadSize conf * 1024 * 1024
    , logger       = logger'
  }
