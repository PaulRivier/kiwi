module Kiwi.Types
  ( -- * Server
    ServerState(..)
  , Context(..)
  , noContext
  , Account(..)
  , Login(..)
  , RequestState(..)
  , Session(..)
  , Sessions
  , ETags
  , ServerM(..)
  , WebM
  , ActM
    -- * Pages and metadata
  , PagesDB(..)
  , Keywords(..)
  , Keyword(..)
  , MetaField(..)
  , MetaData(..)
  , AccessLevel(..)
  , Access
  , Page(..)
  , PageUID
  , SourceName
  , FileKey
  , TagId
  , TagSegments
  , PandocPage(..)
  , CollectedFromDoc(..)
  , CustomMetaData(..)
  , CustomMetaConfig(..)
  , customConfig
  , SourceConfig(..)
  , sourceConfig
  , SourceMode(..)
  , CustomMetaType(..)
  , parseCustomMetaType
  , customMetaTypeName
  , DocIndexKey(..)
  , FieldKey(..)
    -- * Search engine
  , PageSearchEngine
  , PageField(..)
    -- * Config, locales
  , TocSetting(..)
  , parseTocSetting
  , Lang(..)
  , parseLang
  , parseLangSetting
  , showLangSetting
  , parseBool
  , readCustomValue
  , showValue
  , showBool
  , langCode
  , langName
  , LangSetting(..)
  , defaultLangSetting
  , baseLang
  , UI_Lang(..)
  , parseUILang
  , Locales(..)
  ) where

import           Control.Concurrent.MVar (MVar)
import           Control.Concurrent.QSem (QSem)
import           Control.Monad.IO.Unlift (MonadUnliftIO)
import           Control.DeepSeq (NFData)
import           Control.Monad.Reader
import qualified Data.ByteString as BS
import           Data.IORef
import           Data.Ix (Ix)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import           Data.Maybe (mapMaybe)
import           Data.SearchEngine
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Time as Time
import           GHC.Generics (Generic)
import qualified System.FilePath as FP
import qualified Text.Pandoc.Definition as PD
import           Text.Read (readMaybe)
import           Web.Scotty.Trans

import           Kiwi.Log (Logger)
import qualified Utils.DocIndex.Restricted as RDI

data ServerState =
  ServerState { kiwiName      :: T.Text
              , contentDir    :: FP.FilePath
              , kiwiDir       :: FP.FilePath
              , editorCommand :: Maybe (FP.FilePath, [String])
              , uiLang        :: UI_Lang
              , kiwiPort      :: Int
              , accounts      :: IORef [Account]  -- ^ read again from the file
                                                  -- at each login and reload
              , accountsLock  :: MVar ()  -- ^ serializes accounts reloads
              , loginSem      :: QSem  -- ^ limits concurrent password hashes
              , sessions      :: MVar Sessions
              , requestState  :: RequestState  -- ^ the only part that
                                               -- depends on the request
              , pagesDB       :: IORef PagesDB
              , pagesDBLock   :: MVar ()  -- ^ serializes pagesDB updates
              , etags         :: MVar ETags
              , tocSetting    :: TocSetting
              , secureCookie  :: Bool
              , agentGuide    :: Maybe FP.FilePath  -- ^ file of the guide of
                                                    -- the user for the agents (API)
              , maxUploadSize :: Integer  -- ^ largest file sent by the
                                          -- editor, in bytes
              , logger        :: Logger
              }


-- | Navigation context, kept in the query string of the links, so that each
-- browser tab has its own
data Context =
  Context { contextSources :: S.Set T.Text  -- ^ navigation restricted to these
                                            -- sources, all if empty
          , contextArchive :: Bool          -- ^ in the archived pages only,
                                            -- instead of the other ones
          }

-- | Context of a new navigation: all the sources, not archived pages
noContext :: Context
noContext = Context S.empty False


data Account =
  Account { accountId :: T.Text
          , accountSalt :: T.Text
          , accountHash :: T.Text
          , accountGroups :: [T.Text]
          }
  deriving (Eq)

-- | The salt and the hash are not shown
instance Show Account where
  show a = concat [ "Account ", show (accountId a), " <salt> <hash> "
                  , show (accountGroups a) ]

-- | User of a request
data Login =
  Login { loginUser   :: T.Text         -- ^ user id
        , loginGroups :: [T.Text]       -- ^ current groups of the account
        , loginTime   :: Time.UTCTime   -- ^ login time
        }
  deriving (Eq, Show)

-- | What depends on the request in the server state, set by
-- 'Kiwi.Controller.withLogin' and 'Kiwi.Controller.withContext'
data RequestState =
  RequestState { login   :: Maybe Login
               , context :: Context
               }

data Session =
  Session { sessionUser   :: T.Text
          , sessionSaltFp :: T.Text  -- ^ fingerprint of the salt of the account
                                     -- (see 'Kiwi.Auth.saltFingerprint')
          , sessionTime   :: Time.UTCTime  -- ^ login time
          }
  deriving (Eq, Show)

-- | Sessions, by the hash of their token (see 'Kiwi.Auth.hashToken')
type Sessions = M.Map T.Text Session

-- | ETags of the HTML pages sent, with the generation of the pages they were
-- rendered from (see 'Kiwi.Controller.withETag'). A page depends on its URL
-- (with the navigation context) and on its reader: the user name is
-- displayed, and the groups give the visible pages.
type ETags = M.Map (Maybe (T.Text, [T.Text]), BS.ByteString) (Int, BS.ByteString)

newtype ServerM a = ServerM { runServerM :: ReaderT ServerState IO a }
  deriving (Applicative, Functor, Monad, MonadIO, MonadReader ServerState, MonadUnliftIO)


type WebM a = ScottyT ServerM a
type ActM a = ActionT ServerM a

data PagesDB =
  PagesDB { defaultMeta   :: MetaData
          , customMetaConfig :: [CustomMetaConfig]
          , sourcesConfig :: [SourceConfig]
          -- | the sources: the folders of the content folder (not hidden)
          -- at the last load, those without page included, with their mode
          , dbSources :: M.Map SourceName SourceMode
          , dbGeneration :: Int  -- ^ number of loads (see 'Kiwi.PagesDB.updatePagesDB')
          -- | files that are not loaded: (source, path in its pages folder,
          -- reason), by source then path
          , loadErrors :: [(SourceName, FP.FilePath, T.Text)]
          -- | (source, uid) of the files of the sources that are not pages
          -- (see "Kiwi.Files"), and their path from the top of their source
          , sourceFiles :: M.Map FileKey FP.FilePath
          , pagesIndex :: RDI.RestrictedDocIndex Page PageUID MetaField DocIndexKey
          , searchEngine :: PageSearchEngine
          -- | what the update of the keywords of the pages needs (see
          -- "Kiwi.Keywords"; the keywords are in the pages)
          , dbKeywordsState :: Keywords }

-- | What the update of the keywords of the pages needs (see
-- 'Kiwi.Keywords.updateKeywords'): a load computes those of the pages read
-- again, with the number of pages of each term updated; the keywords of the
-- other pages are computed again only from time to time, as they depend on
-- the other pages
data Keywords =
  Keywords { kwDocs :: !(M.Map T.Text Int)          -- ^ number of pages of each term
           , kwChanges :: !Int  -- ^ pages read again or removed since the start (only grows)
           , kwFullAt :: !Int   -- ^ 'kwChanges' at the last computation of every page
           }


-- | A keyword of a page: its term (stem, compared between the pages, see
-- "Kiwi.Related"), and the word written for it in the page (shown)
data Keyword = Keyword { keywordStem :: !T.Text, keywordWord :: !T.Text }
  deriving (Generic, Eq, Show)


data MetaField = FieldSource
               | FieldTag
               | FieldAccess
               | FieldLang
               | FieldLink
               | FieldFile     -- ^ (source, uid) of the files linked
               | FieldArchive  -- ^ every page, archived or not
               | FieldKeyword  -- ^ stems of the keywords (see 'pageKeywords')
               | FieldCustom T.Text
  deriving (Show, Read, Eq, Ord)


-- | Metadata of a header (see "Kiwi.Meta"): absent fields are 'Nothing'. The
-- defaults of the config, and the metadata of a page (its header merged over
-- the defaults) have the same type.
data MetaData =
  MetaData { metaUid :: Maybe T.Text
           -- | the former uids of the page, replaced by kiwi (see
           -- 'Kiwi.PagesDB.updatePagesDB')
           , metaPreviousUids :: Maybe [T.Text]
           , metaTitle :: Maybe T.Text
           -- | short description of the page, optional (lists of the API,
           -- tooltips of the links)
           , metaSummary :: Maybe T.Text
           , metaTags  :: Maybe [TagId]
           , metaAccess :: Maybe Access
           , metaLang  :: Maybe LangSetting
           , metaArchive :: Maybe Bool
           , metaCustom :: [CustomMetaData]  -- ^ in the order of the config
           -- | fields that kiwi can not use, as written: unknown keys, and
           -- values that can not be read (see 'Kiwi.Meta.invalidMetaValues')
           , metaOther :: M.Map T.Text [T.Text]
           }
  deriving (Generic, Eq, Show)


-- | Right of a group on a page: read, write (content and metadata, except
-- those of 'Kiwi.Meta.adminKeys'), admin (everything)
data AccessLevel = AccessRead | AccessWrite | AccessAdmin
  deriving (Generic, Eq, Ord, Show, Enum, Bounded)

-- | Groups that can read a page, with their right (see 'Kiwi.Meta.parseAccess')
type Access = [(T.Text, AccessLevel)]


-- | The document is not kept, it is parsed again from the content to be
-- displayed (see 'Kiwi.Pandoc.pageDoc'). Fields are strict, so that none keeps it alive through a thunk.
data Page =
  Page { pageUID  :: !PageUID   -- ^ (source, uid of the page), used for routing
       , pageAbsoluteFSPath :: !FP.FilePath  -- ^ path to file, absolute
       , pageMTime :: !Time.UTCTime -- ^ time of file modification from filesystem
       , pageBody :: !T.Text   -- ^ markdown content of the file, without its header
       , pageContentSize :: !Int  -- ^ characters of 'pageBody' (content_size of the API)
       , pageContentLines :: !Int  -- ^ lines of 'pageBody' (content_size of the API)
       -- | the files of its source that it links ("file:"): their uid (see
       -- "Kiwi.Files"), or the target as written when it is not a uid
       , pageFiles :: ![T.Text]
       , pagePlainText :: !T.Text  -- ^ plain text of its content (search, excerpts)
       , pageHeadings :: ![T.Text]  -- ^ plain text of its headings, all levels (keywords)
       , pageTitle :: !T.Text
       , pageSummary :: !(Maybe T.Text)  -- ^ summary metadata, if any
       , pageTags :: ![TagId]
       , pageLang :: !Lang
       , pageAccess :: !Access
       , pageLinks :: ![PageUID]
       , pageArchive :: !Bool  -- ^ only in the archives navigation
       , pageCustomMeta :: ![CustomMetaData]
       , pagePreviousUids :: ![T.Text]  -- ^ uids replaced by kiwi (previous-uids)
       -- | its keywords, the best first (see "Kiwi.Keywords"), none when
       -- read: they are given after the load, with 'pageRelatedNorm' (see
       -- 'Kiwi.Related.withKeywords')
       , pageKeywords :: ![Keyword]
       -- | the sum of the squares of the weights of its features, for the
       -- related pages (see "Kiwi.Related")
       , pageRelatedNorm :: !Double
       }
  deriving (Generic, Show)


-- | Name of a source: the name of its folder, at the top of the content
type SourceName = T.Text

-- | A page: its source and its uid, unique
type PageUID = (SourceName, T.Text)

-- | A file of a source that is not a page (see "Kiwi.Files"): its source and
-- its uid, unique (apart from the uids of the pages)
type FileKey = (SourceName, T.Text)

type TagId = T.Text
type TagSegments = [TagId]

data PandocPage =
  PandocPage { pandocDoc :: PD.Pandoc
             , pandocMeta :: MetaData     -- ^ the header merged over the defaults
             , pandocHeader :: MetaData   -- ^ the header of the file alone
             , pandocPageLinks :: [PageUID]
             , pandocBody :: T.Text       -- ^ markdown content, without the header
             , pandocFiles :: [T.Text]    -- ^ the files linked (see 'pageFiles')
             }
  deriving (Show)

data CollectedFromDoc = CollectedPageLink T.Text -- ^ TargetId
                      | CollectedFile T.Text     -- ^ path of a file (see 'pageFiles')

data CustomMetaData =
  CustomMetaData { cmdName :: T.Text
                 , cmdKeys :: [DocIndexKey]
                 }
  deriving (Generic, Eq, Show)


data CustomMetaConfig = 
  CustomMetaConfig { cmcName    :: T.Text
                   , cmcType    :: CustomMetaType
                   , cmcThreshold :: Float
                   , cmcDescription :: Maybe T.Text  -- ^ what the field is for
                   -- | weight of its values to bring pages together (see
                   -- "Kiwi.Related"); 0: left out
                   , cmcRelating :: Double
                   }
  deriving (Show)

data SourceConfig = 
  SourceConfig { scSourceName :: SourceName
               , scAccess :: Maybe Access  -- ^ default access of the pages
               , scLang :: Maybe LangSetting  -- ^ default lang of the pages
               , scReadOnly :: Bool  -- ^ read-only: kiwi writes no file there
               -- | new-page-auto-location: kiwi chooses the folder of a new
               -- page (see 'Kiwi.Write.kiwiFolder'), else INBOX
               , scAutoLocation :: Bool
               }

-- | The config of a source, when kiwi.ini has a section for it
sourceConfig :: [SourceConfig] -> SourceName -> Maybe SourceConfig
sourceConfig configs source = L.find ((== source) . scSourceName) configs

-- | The config of a custom field, by its name
customConfig :: [CustomMetaConfig] -> T.Text -> Maybe CustomMetaConfig
customConfig configs name = L.find ((== name) . cmcName) configs

-- | Whether kiwi writes in a source (see 'Kiwi.PagesDB.updatePagesDB'): a
-- source is read-only when its config says so, or when its folder is not
-- the top of a git repository; kiwi then writes none of its files
data SourceMode = ReadOnly | WriteAllowed
  deriving (Eq, Show)

data CustomMetaType = CmtText | CmtInt | CmtDate | CmtBool
  deriving (Eq, Show)

-- | Type of a custom metadata in the config: text, int, date or bool
parseCustomMetaType :: T.Text -> Either String CustomMetaType
parseCustomMetaType = parseChoice "metadata type" customMetaTypes

-- | Name of a type of custom metadata, as in the config
customMetaTypeName :: CustomMetaType -> T.Text
customMetaTypeName t = maybe "" fst $ L.find ((== t) . snd) customMetaTypes

-- | The types of custom metadata, by name
customMetaTypes :: [(T.Text, CustomMetaType)]
customMetaTypes = [("text", CmtText), ("int", CmtInt), ("date", CmtDate), ("bool", CmtBool)]


data DocIndexKey = KeyText T.Text
                 | KeyInt Int
                 | KeyDay Time.Day
                 | KeyBool Bool
                 | KeyLang Lang
                 | KeyPairText (T.Text, T.Text)
  -- Read is not derived any more: Lang has no Read instance
  deriving (Generic, Eq, Ord, Show)


class Ord k => FieldKey k where
  toKey :: k -> DocIndexKey
  fromKey :: DocIndexKey -> Maybe k
  fromKeys :: [DocIndexKey] -> [k]
  fromKeys = mapMaybe fromKey

instance FieldKey T.Text where
  toKey = KeyText
  fromKey (KeyText k) = Just k
  fromKey _ = Nothing

instance FieldKey Int where
  toKey = KeyInt
  fromKey (KeyInt k) = Just k
  fromKey _ = Nothing

instance FieldKey Time.Day where
  toKey = KeyDay
  fromKey (KeyDay k) = Just k
  fromKey _ = Nothing

instance FieldKey Bool where
  toKey = KeyBool
  fromKey (KeyBool k) = Just k
  fromKey _ = Nothing

instance FieldKey Lang where
  toKey = KeyLang
  fromKey (KeyLang k) = Just k
  fromKey _ = Nothing

instance FieldKey (T.Text,T.Text) where
  toKey = KeyPairText
  fromKey (KeyPairText k) = Just k
  fromKey _ = Nothing


-- Search Engine

-- | Pages are indexed with the plain text of their content
type PageSearchEngine = SearchEngine Page PageUID PageField NoFeatures

data PageField = TitleField
               | TagsField
               | SummaryField
               | ContentField
  deriving (Eq, Ord, Enum, Bounded, Ix, Show)


-- Config, locales ...
data TocSetting = TocOn | TocOff | TocAuto
  deriving (Eq, Ord, Show)

-- | toc setting of the config: on, off or auto
parseTocSetting :: T.Text -> Either String TocSetting
parseTocSetting = parseChoice "toc setting"
  [("on", TocOn), ("off", TocOff), ("auto", TocAuto)]

data Lang
    = Danish
    | Dutch
    | English
    | Finnish
    | French
    | German
    | Hungarian
    | Italian
    | Norwegian
    | Portuguese
    | Romanian
    | Russian
    | Spanish
    | Swedish
    | Turkish
    deriving (Generic, Show, Eq, Ord, Enum, Bounded)

-- | Lang of a page, as set in the metadata: fixed, or detected from the
-- content, with a fallback when the detection fails ("auto/english")
data LangSetting = LangFixed Lang
                 | LangAuto Lang
  deriving (Generic, Show, Eq)

-- | Lang of the pages when the config does not give one
defaultLangSetting :: LangSetting
defaultLangSetting = LangFixed English

-- | The fixed lang, or the fallback of the detection
baseLang :: LangSetting -> Lang
baseLang (LangFixed l) = l
baseLang (LangAuto l)  = l

-- | Parse a lang field: "french", "auto/french", or "auto" alone, which
-- falls back to english
parseLangSetting :: T.Text -> Either String LangSetting
parseLangSetting t = case map T.strip $ T.splitOn "/" $ T.toLower t of
  ["auto"]    -> Right $ LangAuto English
  ["auto", l] -> LangAuto <$> parseLang l
  [l]         -> LangFixed <$> parseLang l
  _           -> Left $ "invalid lang \"" ++ T.unpack (T.strip t)
                        ++ "\", expected LANG, auto or auto/LANG"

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


-- | Text of a value of the header (a custom field, a lang…), as written in a
-- header, read back by 'readCustomValue': the only form of a value shown to
-- the users and the agents, and in the URLs
showValue :: DocIndexKey -> T.Text
showValue k = case k of
  KeyText t        -> t
  KeyInt i         -> T.pack (show i)
  KeyDay d         -> T.pack $ Time.formatTime Time.defaultTimeLocale "%Y-%m-%d" d
  KeyBool b        -> showBool b
  KeyLang l        -> langName l
  KeyPairText (a, b) -> a <> ":" <> b

-- | A boolean as written in a header: yes or no (read back by 'parseBool')
showBool :: Bool -> T.Text
showBool b = if b then "yes" else "no"

-- | Text of a lang setting, read back by 'parseLangSetting'
showLangSetting :: LangSetting -> T.Text
showLangSetting (LangFixed l) = langName l
showLangSetting (LangAuto l)  = "auto/" <> langName l

-- | Lang name, in lower case (danish … turkish)
parseLang :: T.Text -> Either String Lang
parseLang = parseChoice "lang" [ (langName l, l) | l <- [minBound .. maxBound] ]

-- | Name of a lang, as in the config ("french")
langName :: Lang -> T.Text
langName = T.toLower . T.pack . show

-- | ISO 639-1 code of a lang (html lang attribute, query prefix "fr:"...)
langCode :: Lang -> T.Text
langCode l = case l of
  Danish     -> "da"
  Dutch      -> "nl"
  English    -> "en"
  Finnish    -> "fi"
  French     -> "fr"
  German     -> "de"
  Hungarian  -> "hu"
  Italian    -> "it"
  Norwegian  -> "no"
  Portuguese -> "pt"
  Romanian   -> "ro"
  Russian    -> "ru"
  Spanish    -> "es"
  Swedish    -> "sv"
  Turkish    -> "tr"

data UI_Lang = UI_French
             | UI_English
  deriving (Eq, Show)

-- | ui-lang setting of the config: english or french
parseUILang :: T.Text -> Either String UI_Lang
parseUILang = parseChoice "ui-lang" [("english", UI_English), ("french", UI_French)]


data Locales = Locales
  { loc_Tags :: T.Text
  , loc_TagsList :: T.Text
  , loc_FiltersList :: T.Text
  , loc_PagesList :: T.Text
  , loc_RecentPages :: T.Text
  , loc_Search :: T.Text
  , loc_SearchResults :: T.Text  -- ^ after the number of results
  , loc_SearchNothing :: T.Text
  -- | search of a uid: the page, the file, the pages linking it, when none
  , loc_UidPage :: T.Text
  , loc_UidFile :: T.Text
  , loc_UidLinking :: T.Text
  , loc_UidNothing :: T.Text
  , loc_SearchQuery :: T.Text    -- ^ before the lang of the query, then the query
  , loc_SearchMore :: T.Text     -- ^ after the results, when some are not shown
  , loc_Colon :: T.Text          -- ^ ":", with a space before it in French
  , loc_NotFound :: T.Text
  , loc_BadRequest :: T.Text
  , loc_Forbidden :: T.Text
  , loc_ServerError :: T.Text
  , loc_RemoveFilter :: T.Text
  , loc_PagesWithField :: T.Text  -- ^ title of the link of a metadata field
  , loc_LoginFailed :: T.Text
  , loc_LangCode :: T.Text  -- ^ html lang attribute
  , loc_Contents :: T.Text
  , loc_Login :: T.Text
  , loc_Logout :: T.Text
  , loc_Username :: T.Text
  , loc_Password :: T.Text
  , loc_EditPage :: T.Text      -- ^ in the browser
  , loc_EditLocally :: T.Text   -- ^ with the editor of the config
  , loc_EditBlock :: T.Text     -- ^ the pencil of a block of the page
  , loc_Editing :: T.Text       -- ^ before the title of the page, in the editor
  , loc_Save :: T.Text
  , loc_Cancel :: T.Text
  , loc_CommitMessage :: T.Text  -- ^ placeholder of the message of the commit, in the editor
  , loc_NewPage :: T.Text        -- ^ title of the button of the navigation bar
  , loc_NewPageIn :: T.Text      -- ^ before the source, in the form of a new page
  , loc_NewPageSource :: T.Text  -- ^ heading of the choice of the source
  , loc_PagePlace :: T.Text      -- ^ legend of the folder and name of a new page (admins)
  , loc_PageFolder :: T.Text     -- ^ placeholder of the folder of a new page
  , loc_PageFolderAuto :: T.Text -- ^ button that fills the folder with the choice of kiwi
  , loc_PageFolderAutoTitle :: T.Text  -- ^ its tooltip
  , loc_PageName :: T.Text       -- ^ placeholder of the name of the file of a new page
  , loc_EditorMeta :: T.Text     -- ^ label of the header in the editor
  , loc_EditorBody :: T.Text     -- ^ label of the body in the editor
  -- | the files of the editor: title of the frame, button to send files,
  -- help, button to insert a link, alerts of a file too large or refused
  -- (followed by the reason)
  , loc_EditorFiles :: T.Text
  , loc_AttachFiles :: T.Text
  , loc_EditorFilesHelp :: T.Text
  , loc_InsertFile :: T.Text
  , loc_FileTooLarge :: T.Text
  , loc_FileRefused :: T.Text
  -- | deletion of a page: link of the editor, before the title of the page,
  -- what happens, the pages linking to it, the files that only it links,
  -- the box to delete them, the button, the reasons that make it
  -- impossible, a conflict
  , loc_DeletePage :: T.Text
  , loc_Deleting :: T.Text
  , loc_DeleteHelp :: T.Text
  , loc_DeleteBacklinks :: T.Text
  , loc_DeleteFiles :: T.Text
  , loc_DeleteFilesToo :: T.Text
  , loc_Delete :: T.Text
  , loc_DeleteConflict :: T.Text
  -- | save failures: the page changed meanwhile, the text can not be saved
  -- (followed by the reason), metadata that the user can not change (followed
  -- by their keys)
  , loc_SaveConflict :: T.Text
  , loc_SaveInvalid :: T.Text
  , loc_SaveIgnored :: T.Text
  -- | a value of the header that no page of the source has (suggestions of
  -- the editor)
  , loc_NewMetaValue :: T.Text
  -- | titles of the buttons of the editor toolbar, by name
  , loc_EditorButtons :: [(T.Text, T.Text)]
  , loc_CopyLink :: T.Text
  , loc_Reload :: T.Text
  -- | alerts of the admin actions (app.js): session expired (401), no right
  -- (403), other failure (followed by the HTTP status, if any)
  , loc_ActionSession :: T.Text
  , loc_ActionForbidden :: T.Text
  , loc_ActionFailed :: T.Text
  , loc_Metadata :: T.Text
  , loc_Lang :: T.Text
  , loc_Access :: T.Text
  , loc_Copy :: T.Text
  , loc_Archives :: T.Text
  , loc_AllSources :: T.Text
  , loc_LeaveArchives :: T.Text      -- ^ link of the footer in the archive mode
  -- | the /doctor page: title, broken links, when there is none, files not
  -- loaded, files linked by no page
  , loc_Doctor :: T.Text
  , loc_BrokenLinks :: T.Text
  , loc_NoBrokenLink :: T.Text
  , loc_LoadErrors :: T.Text
  , loc_UnlinkedFiles :: T.Text
  , loc_CopyFileLink :: T.Text
  -- | legend of the pages linking to a page
  , loc_Backlink :: T.Text
  , loc_RelatedPages :: T.Text
  -- | legend of the keywords of a page
  , loc_Keywords :: T.Text
  -- | metadata editor (admins, /metadata-editor): its link on /metadata,
  -- title, help, buttons
  , loc_OpenMetadataEditor :: T.Text
  , loc_MetadataEditor :: T.Text
  , loc_MetaScriptHelp :: T.Text
  , loc_Check :: T.Text
  , loc_Apply :: T.Text
  }
  deriving (Show)

-- | One of the given names, ignoring case and the spaces around. The error
-- message gives the allowed names.
parseChoice :: String -> [(T.Text, a)] -> T.Text -> Either String a
parseChoice what choices t =
  maybe (Left err) Right $ lookup (T.toLower v) choices
  where
    v = T.strip t
    err = concat [ "invalid ", what, " \"", T.unpack v, "\", allowed values: "
                 , T.unpack $ T.intercalate ", " $ map fst choices ]


-- The values that the load of the pages evaluates whole (see
-- 'Kiwi.Pandoc.pageFromText')
instance NFData Page
instance NFData Keyword
instance NFData MetaData
instance NFData AccessLevel
instance NFData CustomMetaData
instance NFData DocIndexKey
instance NFData Lang
instance NFData LangSetting
