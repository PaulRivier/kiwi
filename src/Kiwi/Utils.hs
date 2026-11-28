module Kiwi.Utils
  ( -- * Server state access
    asksK
  , getDB
  , askState
  , askLogin
  , askUser
  , askContext
  , isWritableSource
    -- * Paths
  , sourceDir
  , sourceOfPath
  , pageInSource
    -- * Lists
  , nubSort
  , groupOn
  , groupMap
    -- * DocIndex queries
  , qAny
  , qOnly
  , qHasField
    -- * Files and pages ids
  , isDotFile
  , isValidMdFilename
    -- * IO
  , atomicWrite
  , removeQuietly
  , traverseDir
  , getFileContent
  , timeIO
    -- * Misc
  , splitOnFirst
  , tshow
  , countText
  , lfOnly
  , escapeChars
  , quoteETag
  , unquoteETag
  ) where

import           Control.Exception (IOException, bracketOnError, try)
import           Control.Monad (forM)
import qualified Data.ByteString as BS
import           Control.Monad.Reader
import           Data.Char (isAlphaNum)
import           Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as TSIO
import           GHC.Clock (getMonotonicTime)
import qualified System.Directory as D
import qualified System.FilePath as FP
import           System.IO (hClose, openBinaryTempFile)

import           Kiwi.Types
import qualified Utils.DocIndex as DI

serverM :: MonadTrans t => ServerM a -> t ServerM a
serverM = lift

getDB :: ActM PagesDB
getDB = do
  dbR <- serverM $ asks pagesDB
  liftIO $ readIORef dbR

asksK :: (ServerState -> a) -> ActM a
asksK = serverM . asks

-- | The state of the server
askState :: ActM ServerState
askState = asksK id

-- | The login of the request, if any (see 'Kiwi.Request.withLogin')
askLogin :: ActM (Maybe Login)
askLogin = asksK (login . requestState)

-- | The user of the request: their login, empty when anonymous
askUser :: ActM T.Text
askUser = maybe "" loginUser <$> askLogin

-- | The navigation context of the request (see 'Kiwi.Request.withContext')
askContext :: ActM Context
askContext = asksK (context . requestState)

-- | Whether kiwi writes in this source (see 'SourceMode'); a source unknown
-- at the last load is read-only
isWritableSource :: PagesDB -> SourceName -> Bool
isWritableSource db source = M.lookup source (dbSources db) == Just WriteAllowed


-- | The folder of a source, in the content folder
sourceDir :: FP.FilePath -> SourceName -> FP.FilePath
sourceDir contentDir' source = contentDir' FP.</> T.unpack source

-- | The source of a file of the content folder (its absolute path): the
-- first folder of its path in the content folder
sourceOfPath :: FP.FilePath -> FP.FilePath -> SourceName
sourceOfPath contentDir' path =
  T.pack $ concat $ take 1 $ FP.splitDirectories $ FP.makeRelative contentDir' path

-- | The path of the file of a page from the top of its source
pageInSource :: FP.FilePath -> Page -> FP.FilePath
pageInSource contentDir' p =
  FP.makeRelative (sourceDir contentDir' (fst $ pageUID p)) (pageAbsoluteFSPath p)

nubSort :: Ord a => [a] -> [a]
nubSort = S.toList . S.fromList

-- | The runs of consecutive elements with the same key, with their key
groupOn :: Eq k => (a -> k) -> [a] -> [(k, [a])]
groupOn _ [] = []
groupOn key (x : xs) = (key x, x : same) : groupOn key others
  where (same, others) = span ((== key x) . key) xs

-- | The values of each key, in their order
groupMap :: Ord k => [(k, v)] -> M.Map k [v]
groupMap kvs = M.fromListWith (flip (++)) [ (k, [v]) | (k, v) <- kvs ]

-- DocIndex request helpers

qAny :: (FieldKey key) =>
        field ->
        [key] ->
        DI.Query field DocIndexKey
qAny f keys = DI.Any f $ S.fromList $ map toKey keys

qOnly :: (FieldKey key) =>
         field ->
         key ->
         DI.Query field DocIndexKey
qOnly f key = DI.Only f $ toKey key

qHasField :: field ->
         DI.Query field DocIndexKey
qHasField f = DI.HasField f


isDotFile :: FP.FilePath -> Bool
isDotFile ('.':_) = True
isDotFile _ = False

isValidMdFilename :: FP.FilePath -> Bool
isValidMdFilename [] = False
isValidMdFilename fp@(first:_) = isAlphaNum first &&
                                 elem (FP.takeExtension fp) [".md", ".markdown"]

-- IO

traverseDir :: FP.FilePath -> (FP.FilePath -> Bool) -> IO [FP.FilePath]
traverseDir top include = do
  ds <- D.listDirectory top
  paths <- forM (filter include ds) $ \d -> do
    let path = FP.joinPath [top, d]
    s <- D.doesDirectoryExist path
    if s then traverseDir path include else return [path]
  return (concat paths)


-- | Writes a file atomically: the bytes go to a temporary file of the same
-- folder (a dot file, never loaded as a page), that the action prepares (its
-- mode, its owner: its result is the one of the write), and which then
-- replaces the file. The temporary file is removed on an exception.
atomicWrite :: FP.FilePath -> (FP.FilePath -> IO a) -> BS.ByteString -> IO a
atomicWrite path prepare bytes =
  bracketOnError (openBinaryTempFile (FP.takeDirectory path) ("." ++ FP.takeFileName path))
                 (\(tmp, h) -> hClose h >> removeQuietly tmp)
                 (\(tmp, h) -> do
                     BS.hPut h bytes
                     hClose h
                     r <- prepare tmp
                     D.renameFile tmp path
                     return r)

-- | Removes a file, if it can (it may be gone already)
removeQuietly :: FP.FilePath -> IO ()
removeQuietly p = () <$ (try (D.removeFile p) :: IO (Either IOException ()))

getFileContent :: FP.FilePath -> IO (Maybe T.Text)
getFileContent p = do
    fileExists <- D.doesFileExist p
    if fileExists then do
      content <- TSIO.readFile p
      return $ Just content
    else return Nothing


-- | Result of the action, and the time elapsed while running it, in seconds
timeIO :: IO a -> IO (a, Double)
timeIO x = do
  bef <- getMonotonicTime
  res <- x
  aft <- getMonotonicTime
  return (res, aft - bef)


-- | The text of a value, as 'show' writes it
tshow :: Show a => a -> T.Text
tshow = T.pack . show

-- | A number of things: "1 page", "2 pages" (the name of one thing, given,
-- takes an "s" for any other number)
countText :: Int -> T.Text -> T.Text
countText n what = T.concat [tshow n, " ", what, if n == 1 then "" else "s"]

-- | The text with LF line ends only (the text areas of the browsers, and
-- some clients, send CRLF)
lfOnly :: T.Text -> T.Text
lfOnly = T.replace "\r\n" "\n"

-- | The text with each of these characters escaped by a backslash
escapeChars :: [Char] -> T.Text -> T.Text
escapeChars cs = T.concatMap (\c -> if c `elem` cs then T.pack ['\\', c] else T.singleton c)

-- | A hash (the version of a part of a page) as an entity tag of HTTP,
-- between quotes
quoteETag :: T.Text -> T.Text
quoteETag h = "\"" <> h <> "\""

-- | The hash of an entity tag, without its quotes
unquoteETag :: T.Text -> T.Text
unquoteETag = T.filter (/= '"')

splitOnFirst :: T.Text -> T.Text -> Maybe (T.Text, T.Text)
splitOnFirst sep t = case T.breakOn sep t of
  (_, "") -> Nothing
  (pref,rst) -> Just (pref, T.drop (T.length sep) rst)
