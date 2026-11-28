-- | What the handlers of the web ("Kiwi.Controller") and of the API
-- ("Kiwi.Api") share about a request: its login and navigation context, the
-- pages it can read, the pages as their files are now, its origin, the
-- ETags of the pages, and the answers (text, errors, pages of errors).
module Kiwi.Request
  ( -- * Login and context
    withLogin
  , asLogin
  , withContext
  , ifAdmin
  , withAccount
    -- * Pages
  , restrictDB
  , getDBs
  , getRestrictedDB
  , hasArchives
  , findPage
  , findFreshPage
  , relatedOf
    -- * Origin, ETags
  , sameOrigin
  , withETag
  , htmlETag
    -- * Answers
  , answer
  , failWith
  , failureAnswer
  , logMsg
  , serveNotFound
  , serveBadRequest
  , serveForbidden
  , serveFailure
  , serveError
  ) where

import           Control.Concurrent.MVar (modifyMVar_, readMVar)
import           Control.Exception (SomeException, fromException)
import           Control.Monad.Reader
import           Crypto.Hash (SHA1, hashlazy)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import           Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Network.HTTP.Types as Net
import qualified Network.Wai as Wai
import           Web.Scotty.Trans (ScottyException (..), html, queryParams, request, setHeader, status)
import qualified Web.Scotty.Trans as Scotty

import qualified Kiwi.Auth as Auth
import qualified Kiwi.Edit as Edit
import qualified Kiwi.Log as L
import qualified Kiwi.Related as Related
import           Kiwi.Types (ActM)
import qualified Kiwi.Types as K
import           Kiwi.Utils (asksK, askContext, askLogin, askState, getDB, tshow)
import qualified Kiwi.View as V
import qualified Kiwi.Write as Write
import qualified Utils.DocIndex.Restricted as RDI


-- | Text answer
answer :: T.Text -> ActM ()
answer = Scotty.text . TL.fromStrict

-- | Error answer, with its status
failWith :: Net.Status -> T.Text -> ActM ()
failWith st msg = status st >> answer msg

-- | The status and the text of the answer to a write that failed (see
-- 'Edit.SaveFailure'), the answer to a conflict given (it differs for the
-- browser editor, the API and the deletion)
failureAnswer :: (Net.Status, T.Text) -> Edit.SaveFailure -> (Net.Status, T.Text)
failureAnswer conflict f = case f of
  Edit.SaveConflict -> conflict
  Edit.SaveNotApplied e -> (Net.status409, T.pack e)
  Edit.SaveInvalid e -> (Net.status400, T.pack e)
  Edit.SaveForbidden e -> (Net.status403, T.pack e)
  Edit.SaveFailed e -> (Net.status500, T.pack e)

-- | Logs a message of the request, at this level
logMsg :: L.LogLevel -> T.Text -> ActM ()
logMsg level msg = do
  logger <- asksK K.logger
  liftIO $ logger level msg

-- | Set login from session cookie, if the session exists, has not expired,
-- and its account still exists (with the current groups of the account)
withLogin :: ActM a -> ActM a
withLogin run = do
  login' <- Auth.requestLogin
  asLogin login' run

-- | Runs the action with this login (an API token, see 'withLogin' for the
-- session cookie)
asLogin :: Maybe K.Login -> ActM a -> ActM a
asLogin l = local (\ss -> ss { K.requestState = (K.requestState ss) { K.login = l } })

-- | Set the navigation context from the parameters of the URL (see
-- 'Url.contextParams'), so that each browser tab keeps its own. Unknown sources
-- are ignored, and "archive" can only be "yes".
withContext :: ActM () -> ActM ()
withContext run = do
  params <- queryParams
  db <- getDB
  let known = RDI.getFieldKeys (K.pagesIndex db) K.FieldSource
      sources = S.fromList [ s | ("source", s) <- params, K.KeyText s `elem` known ]
  case [ v | ("archive", v) <- params ] of
    vs | all (== "yes") vs ->
           local (\ss -> ss { K.requestState = (K.requestState ss)
                               { K.context = K.Context sources (not $ null vs) } }) run
    _ -> serveBadRequest "invalid value for archive"

-- | Runs the action for an admin (see 'withLogin'), else 401 or 403 (see
-- 'serveForbidden')
ifAdmin :: ActM () -> ActM ()
ifAdmin run = withLogin $ do
  admin <- Auth.isAdmin
  if admin then run else serveForbidden

-- | Runs the action with the account of the request (see 'withLogin'), else
-- 401 (see 'serveForbidden'): the writes need one (see "Kiwi.Write")
withAccount :: (K.Login -> ActM ()) -> ActM ()
withAccount run = askLogin >>= maybe serveForbidden run

-- | The pages the user can read, archived or not according to the context
getRestrictedDB :: ActM K.PagesDB
getRestrictedDB = snd <$> getDBs

-- | The pages that the user can read, archived or not (see
-- 'Auth.readableQuery'): a view of the pages, nothing is copied
restrictDB :: Maybe K.Login -> Bool -> K.PagesDB -> K.PagesDB
restrictDB loginM archive db =
  db { K.pagesIndex = RDI.narrow (K.pagesIndex db) (Auth.readableQuery loginM archive) }

-- | The pages of one read (see 'getDB'): all of them, and those that the
-- user can read, archived or not according to the context (see
-- 'restrictDB'). Two reads could see two loads.
getDBs :: ActM (K.PagesDB, K.PagesDB)
getDBs = do
  db <- getDB
  loginM <- askLogin
  archive <- K.contextArchive <$> askContext
  return (db, restrictDB loginM archive db)

-- | Whether the user can read archived pages
hasArchives :: Maybe K.Login -> K.PagesDB -> Bool
hasArchives loginM db = not $ S.null $ RDI.queryIdSet (K.pagesIndex db) (Auth.readableQuery loginM True)

-- | The page of this uid among these pages, if any
findPage :: K.PagesDB -> K.PageUID -> Maybe K.Page
findPage db pgId = RDI.findDoc (K.pagesIndex db) pgId

-- | The page of this uid, as its file is now (see 'Write.freshPage'): the
-- pages read after it (by 'getDB') are those of the reload, if any
findFreshPage :: K.PageUID -> ActM (Maybe K.Page)
findFreshPage pgId = do
  db <- getDB
  case findPage db pgId of
    Nothing -> return Nothing
    Just p -> do
      ss <- askState
      liftIO $ Write.freshPage ss p

-- | The pages related to a page (see "Kiwi.Related"), among the pages of the
-- index (restricted, see 'getRestrictedDB') in the sources of the context,
-- the given ones left out
relatedOf :: K.PagesDB -> ActM (S.Set K.PageUID -> K.Page -> [K.Page])
relatedOf db = do
  ctxSources <- K.contextSources <$> askContext
  let kept excluded uid = not (S.member uid excluded)
                          && (S.null ctxSources || S.member (fst uid) ctxSources)
  return $ \excluded -> Related.relatedPages (K.customMetaConfig db) (K.pagesIndex db) (kept excluded)

-- | Whether the Origin header of the request, if any (browsers send it with
-- their POST requests), has the host of the request, or the one forwarded by
-- a reverse proxy
sameOrigin :: ActM Bool
sameOrigin = do
  headers <- Wai.requestHeaders <$> request
  let hosts = mapMaybe (`lookup` headers) ["Host", "X-Forwarded-Host"]
  return $ case lookup "Origin" headers of
    Nothing -> True
    Just o  -> any (\h -> o `elem` ["http://" <> h, "https://" <> h]) hosts

-- | Maximum number of ETags kept: beyond it, they are all forgotten
maxETags :: Int
maxETags = 10000

-- | Key of the ETag of the request: its reader, and its URL
etagKey :: ActM (Maybe (T.Text, [T.Text]), BS.ByteString)
etagKey = do
  req <- request
  loginM <- askLogin
  return ( (\l -> (K.loginUser l, K.loginGroups l)) <$> loginM
         , Wai.rawPathInfo req <> Wai.rawQueryString req )

-- | Runs the action, unless the browser already has its page: when the
-- request has the ETag kept for it by 'htmlETag', and the pages have not
-- been loaded again since, the answer is 304 without rendering anything. A
-- reload makes every ETag obsolete, since a page also depends on the other
-- ones (backlinks, broken links, lists). Must be run inside 'withLogin'.
withETag :: ActM () -> ActM ()
withETag run = do
  key <- etagKey
  sent <- lookup Net.hIfNoneMatch . Wai.requestHeaders <$> request
  known <- liftIO . fmap (M.lookup key) . readMVar =<< asksK K.etags
  gen <- K.dbGeneration <$> getDB
  case (sent, known) of
    (Just t, Just (g, etag)) | g == gen && t == etag -> do
      etagHeaders etag
      status Net.status304
    _ -> run

-- | Sends the page, rendered from the given pages, with an ETag that is kept
-- for 'withETag'
htmlETag :: K.PagesDB -> TL.Text -> ActM ()
htmlETag db r = do
  key <- etagKey
  let etag = BS.concat [ "W/\"", TE.encodeUtf8 $ tshow $
                                 hashlazy @SHA1 (TLE.encodeUtf8 r), "\"" ]
      keep m = M.insert key (K.dbGeneration db, etag) $
               if M.size m >= maxETags then M.empty else m
  ref <- asksK K.etags
  liftIO $ modifyMVar_ ref $ \m -> return $! keep m
  etagHeaders etag
  html r

-- | The browser keeps the page, and checks its ETag at each use
etagHeaders :: BS.ByteString -> ActM ()
etagHeaders etag = do
  setHeader "ETag" $ TL.fromStrict $ TE.decodeUtf8 etag
  setHeader "Cache-Control" "private, no-cache"

serveNotFound :: ActM ()
serveNotFound = do
  r <- V.renderNotFound
  status Net.status404
  html r

serveBadRequest :: T.Text -> ActM ()
serveBadRequest err = do
  r <- V.renderBadRequest err
  status Net.status400
  html r

-- | 403 for a logged in user without the right, 401 for an anonymous one,
-- who may have it once logged in
serveForbidden :: ActM ()
serveForbidden = do
  loginM <- askLogin
  r <- V.renderForbidden
  status $ if isJust loginM then Net.status403 else Net.status401
  html r

-- | An error of the server (500): it is logged, and not detailed on the page
serveFailure :: T.Text -> ActM ()
serveFailure e = do
  logMsg L.Error $ "request failed: " <> Auth.sanitizeLogText e
  r <- V.renderServerError
  status Net.status500
  html r

-- | Answer to an exception of an action (the default handler of the routes).
-- A parameter of the request that is missing or can not be read is an error
-- of the client (400). Anything else is an error of the server (500): it is
-- logged, and not detailed on the page.
serveError :: SomeException -> ActM ()
serveError e = case fromException e of
  Just (PathParameterNotFound k) -> missing k
  Just (QueryParameterNotFound k) -> missing k
  Just (FormFieldNotFound k) -> missing k
  Just (FailedToParseParameter k _ _) -> serveBadRequest $ "invalid value for " <> k
  _ -> serveFailure $ tshow e
  where missing k = serveBadRequest $ "missing parameter: " <> k
