module Kiwi.Utils
  ( -- * Server state access
    asksK
  , getDB
  , isWritableSource
    -- * Metadata
  , parseLangSetting
  , pageContent
  , inlinesText
  , parseBool
  , readCustomValue
  , showCustomValue
  , showLangSetting
    -- * Lists
  , nubSort
    -- * DocIndex queries
  , qAny
  , qOnly
  , qHasField
    -- * Files and pages ids
  , isDotFile
  , isValidMdFilename
    -- * IO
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

import           Control.Monad (forM)
import           Control.Monad.Reader
import           Data.Char (isAlphaNum)
import           Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as TSIO
import qualified Data.Time as Time
import           GHC.Clock (getMonotonicTime)
import qualified System.Directory as D
import qualified System.FilePath as FP
import qualified Text.Pandoc.Definition as PD
import qualified Text.Pandoc.Walk as PW
import           Text.Read (readMaybe)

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

-- | Whether kiwi writes in this source (see 'SourceMode'); a source unknown
-- at the last load is read-only
isWritableSource :: PagesDB -> SourceName -> Bool
isWritableSource db source = M.lookup source (dbSources db) == Just WriteAllowed


nubSort :: Ord a => [a] -> [a]
nubSort = S.toList . S.fromList

-- | Parse a lang field: "french", "auto/french", or "auto" alone, which
-- falls back to english
parseLangSetting :: T.Text -> Either String LangSetting
parseLangSetting t = case map T.strip $ T.splitOn "/" $ T.toLower t of
  ["auto"]    -> Right $ LangAuto English
  ["auto", l] -> LangAuto <$> parseLang l
  [l]         -> LangFixed <$> parseLang l
  _           -> Left $ "invalid lang \"" ++ T.unpack (T.strip t)
                        ++ "\", expected LANG, auto or auto/LANG"

-- | Text of the page content, for indexing and search excerpts. The blocks
-- (paragraphs, headers, table cells, lines…) are separated by a space, so
-- that the last word of a block is not stuck to the first one of the next.
-- A new text, never a slice of the texts of the document (those of
-- commonmark are slices of a copy of the whole content): 'inlinesText'
-- joins several pieces, since every block is between two spaces.
pageContent :: PD.Pandoc -> T.Text
pageContent = T.unwords . T.words . inlinesText . PW.walk spaced
  where
    spaced :: PD.Block -> PD.Block
    spaced b = case b of
      PD.Plain is          -> PD.Plain (sp is)
      PD.Para is           -> PD.Para (sp is)
      PD.Header n a is     -> PD.Header n a (sp is)
      PD.LineBlock ls      -> PD.LineBlock (map sp ls)
      PD.DefinitionList ds -> PD.DefinitionList [ (sp t, d) | (t, d) <- ds ]
      _                    -> b
    sp is = PD.Space : is ++ [PD.Space]

-- | Text of the inlines of a document or of a part of it, at any depth,
-- without formatting (index, table of contents, alt attributes)
inlinesText :: PW.Walkable PD.Inline a => a -> T.Text
inlinesText = PW.query textOf
  where
    textOf :: PD.Inline -> T.Text
    textOf (PD.Str s)    = s
    textOf (PD.Code _ s) = s
    textOf (PD.Math _ s) = s
    textOf PD.Space      = " "
    textOf PD.SoftBreak  = " "
    textOf PD.LineBreak  = " "
    textOf _          = ""


-- | yes, true, 1 or no, false, 0, ignoring case
parseBool :: T.Text -> Maybe Bool
parseBool b = case T.toLower (T.strip b) of
  v | v `elem` ["yes", "true", "1"] -> Just True
    | v `elem` ["no", "false", "0"] -> Just False
    | otherwise -> Nothing


-- | Value of a custom metadata, if it can be read for its type
readCustomValue :: CustomMetaType -> T.Text -> Maybe DocIndexKey
readCustomValue t v = case t of
  CmtText -> Just $ KeyText v
  CmtInt  -> KeyInt <$> readMaybe (T.unpack v)
  CmtDate -> KeyDay <$> Time.parseTimeM True Time.defaultTimeLocale "%Y-%-m-%-d"
                                        (T.unpack v)
  CmtBool -> KeyBool <$> parseBool v


-- | Text of a custom metadata value, read back by 'readCustomValue'
showCustomValue :: DocIndexKey -> T.Text
showCustomValue k = case k of
  KeyText t        -> t
  KeyInt i         -> T.pack $ show i
  KeyDay d         -> T.pack $ Time.formatTime Time.defaultTimeLocale "%Y-%m-%d" d
  KeyBool b        -> if b then "yes" else "no"
  KeyLang l        -> langName l
  KeyPairText (a, b) -> a <> ":" <> b

-- | Text of a lang setting, read back by 'parseLangSetting'
showLangSetting :: LangSetting -> T.Text
showLangSetting (LangFixed l) = langName l
showLangSetting (LangAuto l)  = "auto/" <> langName l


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
