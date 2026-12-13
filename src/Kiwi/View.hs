module Kiwi.View
  ( renderPage
  , PageView (..)
  , renderBrowseAll
  , BrowseAll (..)
  , Toggle (..)
  , BrowseMenu
  , BrowseFilters
  , PagesListing (..)
  , renderSearchResults
  , SearchResults (..)
  , renderUidSearch
  , UidSearch (..)
  , renderDoc
  , renderEditor
  , Editor (..)
  , EditTarget (..)
  , EditedPage (..)
  , NewPlace (..)
  , VocabularyEntry (..)
  , renderNewPageSources
  , DeleteForm (..)
  , renderDeletePage
  , getLocales
  , renderPreview
  , BySource
  , MetaEntry (..)
  , renderMetadata
  , MetaFieldView (..)
  , renderMetadataEditor
  , renderDoctor
  , Doctor (..)
  , renderLoginForm
  , LoginAttempt (..)
  , renderNotFound
  , renderBadRequest
  , renderForbidden
  , renderServerError
  , insertFileLink
  , cmLink        -- exported for tests
  , pageView      -- exported for tests
  , runView       -- exported for tests
  , anonymousCtx  -- exported for tests
  ) where

import           Control.Monad (forM_, unless, when)
import           Control.Monad.Reader (Reader, asks, runReader)
import qualified Data.Aeson as A
import           Data.Functor.Identity (runIdentity)
import           Data.List (elemIndex, intersperse)
import           Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import           Data.Tree (Forest, Tree (..))
import           Lucid
import           Lucid.Base (commuteHtmlT2, hoistHtmlT, makeAttributes)
import qualified Text.Pandoc.Definition as PD
import qualified Text.Pandoc.Walk as PW
import qualified System.FilePath as FP

import qualified Kiwi.Locales as Loc
import qualified Kiwi.Types as K
import           Kiwi.Types (ActM)
import qualified Kiwi.Auth as Auth
import qualified Kiwi.Browse as Browse
import           Kiwi.Tags (prettyTag)
import qualified Kiwi.Url as Url
import           Kiwi.PlainText (inlinesText)
import           Kiwi.Utils (asksK, escapeChars, getDB, tshow, askLogin, askContext)
import           Kiwi.HtmlWriter (PageLookup, writeHtml5)
import           Kiwi.Pandoc (linksInContext)
import           Kiwi.Search (Excerpt)
import           Kiwi.Files (isImagePath, servedName)


-- | What the views know about the current request
data ViewCtx = ViewCtx { ctxLocales :: K.Locales
                       , ctxLogin   :: Maybe T.Text   -- ^ user id
                       , ctxIsAdmin :: Bool
                       , ctxCanEdit :: Bool           -- ^ an editor is set
                       , ctxToc     :: K.TocSetting
                       , ctxContext :: K.Context      -- ^ navigation context
                       -- | the sources where the user can create a page
                       , ctxCreatable :: [T.Text]
                       , ctxArchives :: Bool          -- ^ the user can read archives
                       -- | all the sources of the kiwi, in order: the rank of
                       -- each one gives its mark (see 'sourceClass')
                       , ctxSources :: [K.SourceName]
                       }

getViewCtx :: ActM ViewCtx
getViewCtx = ViewCtx <$> getLocales
                     <*> (fmap K.loginUser <$> askLogin)
                     <*> Auth.isAdmin
                     <*> (isJust <$> asksK K.editorCommand)
                     <*> asksK K.tocSetting
                     <*> askContext
                     <*> (Auth.creatableSources <$> getDB <*> askLogin)
                     <*> (Auth.hasArchives <$> askLogin <*> getDB)
                     <*> (M.keys . K.dbSources <$> getDB)

-- | The request of an anonymous user, with these texts and this navigation
-- context: no editor, the table of contents shown, no source to create in,
-- no archive, no source
anonymousCtx :: K.Locales -> K.Context -> ViewCtx
anonymousCtx loc ctx = ViewCtx loc Nothing False False K.TocOn ctx [] False []

getLocales :: ActM K.Locales
getLocales = Loc.locales <$> asksK K.uiLang

-- | HTML that reads what it needs of the request (see 'ViewCtx'): its texts
-- by 'askLoc', its navigation context by @asks ctxContext@
type View = HtmlT (Reader ViewCtx)

runView :: ViewCtx -> View () -> Html ()
runView vctx v = runReader (commuteHtmlT2 v) vctx

-- | HTML that reads nothing of the request (a document of 'writeHtml5') in a
-- view
fromHtml :: Html () -> View ()
fromHtml = hoistHtmlT (pure . runIdentity)

-- | The texts of the interface
askLoc :: View K.Locales
askLoc = asks ctxLocales

-- | One text of the interface
locText :: (K.Locales -> T.Text) -> View ()
locText f = toHtml . f =<< askLoc

-- | Actions of the navigation bar
data Actions = PageActions K.Page Bool  -- ^ edit the page in the browser (with
                                        -- the write right) or with the
                                        -- editor (admins), copy a link to
                                        -- it, reload
             | ReloadAction
             | NoActions           -- ^ documentation views

-- | What surrounds the content of a page (see 'layout')
data Frame = Frame
  { frTitle   :: K.Locales -> T.Text  -- ^ title of the page
  , frActions :: Actions              -- ^ buttons of the navigation bar
  , frToc     :: Maybe PD.Pandoc      -- ^ document of the table of contents
  , frQuery   :: T.Text               -- ^ text of the search field
  , frEditor  :: Bool                 -- ^ loads the markdown editor
  -- | link of the footer to switch between the archives and the other
  -- pages, when it keeps more than the context (the request of the browse
  -- page)
  , frArchiveSwitch :: Maybe T.Text
  }

-- | A frame with this title: reload button, no table of contents, empty
-- search field, no editor, the archive switch of the context
frame :: (K.Locales -> T.Text) -> Frame
frame title = Frame title ReloadAction Nothing T.empty False Nothing

-- | Renders a complete HTML document: the frame and the content
renderView :: Frame -> View () -> ActM TL.Text
renderView fr content = do
  vctx <- getViewCtx
  return $ renderText $ runView vctx $ layout fr content


-- | What the view of a page shows
data PageView = PageView
  { pvPage :: K.Page
  , pvCanWrite :: Bool         -- ^ the user can write it
  , pvDoc :: PD.Pandoc         -- ^ its content
  , pvLookup :: PageLookup     -- ^ the pages that the user can read: the links
                               -- of the document to the others are broken
  , pvBacklinks :: [K.Page]    -- ^ the pages linking to it
  , pvRelated :: [K.Page]      -- ^ its related pages, backlinks left out
  , pvKeywords :: [T.Text]     -- ^ its keywords, the best first
  }

-- | A page, its document and the pages linking to it (see 'PageView')
renderPage :: PageView -> ActM TL.Text
renderPage pv =
  renderView (frame $ const $ K.pageTitle $ pvPage pv)
               { frActions = PageActions (pvPage pv) (pvCanWrite pv), frToc = Just $ pvDoc pv }
             (pageView pv)

-- | What the editor shows (see 'editorView')
data Editor = Editor
  { edTarget :: EditTarget
  , edMeta :: T.Text                       -- ^ the header
  , edBody :: T.Text                       -- ^ the body
  , edLine :: Int                          -- ^ line of the body where it starts, from 1
  , edVocabulary :: [VocabularyEntry]      -- ^ for the header
  , edFiles :: [(T.Text, FP.FilePath)]     -- ^ the files that the page links: uid, path
  }

-- | Editor of a page, or form of a new page, with a field for the message of
-- the commit
renderEditor :: Editor -> ActM TL.Text
renderEditor ed =
  renderView (frame title) { frActions = NoActions, frEditor = True } $ editorView ed
  where
    title loc = case edTarget ed of
      EditPage e -> K.loc_Editing loc <> K.loc_Colon loc <> " " <> K.pageTitle (epPage e)
      NewPage source _ -> K.loc_NewPageIn loc <> " " <> source

-- | The sources where the user can create a page, each one a link to the
-- form of a new page there
renderNewPageSources :: [T.Text] -> ActM TL.Text
renderNewPageSources sources =
  renderView (frame K.loc_NewPage) $ div_ [class_ "new-page-sources"] $ do
    h1_ $ locText K.loc_NewPageSource
    ul_ $ forM_ sources $ \s -> li_ $ a_ [href_ (Url.newPageUrl s)] $ toHtml s

-- | HTML of a document previewed in the editor, with the links to the pages
-- that do not exist (according to the predicate) marked as broken
renderPreview :: PageLookup -> PD.Pandoc -> TL.Text
renderPreview findPage doc = renderText $ writeHtml5 findPage doc

-- | A document embedded in kiwi (README...), with its title as heading if
-- given
renderDoc :: T.Text -> Maybe T.Text -> PD.Pandoc -> ActM TL.Text
renderDoc title headingM doc =
  renderView (frame $ const title) { frActions = NoActions, frToc = Just doc } $
    div_ [class_ "page-view"] $ do
      forM_ headingM $ h1_ [class_ "page-title"] . toHtml
      -- links of embedded documents are not relative to any source
      tocInline doc
      div_ [class_ "document"] $ fromHtml $ writeHtml5 (const $ Just Nothing) doc

-- | Key of an union field, with a link to add it to the request, or to
-- remove it when it is selected
data Toggle = Toggle { toggleLabel    :: T.Text
                     , toggleTarget   :: T.Text
                     , toggleSelected :: Bool
                     }
  deriving (Eq, Show)

-- | Keys of the union fields, by field
type BrowseToggles = [(K.MetaField, [Toggle])]

-- | Links (label, target) to narrow the request, by field, with a link to
-- the pages having the field, if any
type BrowseMenu = [(K.MetaField, Maybe T.Text, [(T.Text, T.Text)])]

-- | Keys of the request: field, label of the key (none for the pages having
-- the field), and link to remove it
type BrowseFilters = [(K.MetaField, Maybe T.Text, T.Text)]

-- | Pages listed on the browse page
data PagesListing = RecentPages  -- ^ only the latest modified ones
                  | AllPages     -- ^ all the pages matching the request
  deriving (Eq, Show)

-- | Contents of the browse page (see 'Kiwi.Controller.serveBrowseAll'),
-- except the link to switch between the archives and the other pages
data BrowseAll = BrowseAll
  { baToggles  :: BrowseToggles  -- ^ keys of union fields
  , baAllSources :: T.Text       -- ^ the request in every source
  , baNextStep :: BrowseMenu     -- ^ links narrowing the request
  , baActive   :: BrowseFilters  -- ^ keys of the request, with links removing them
  , baListing  :: PagesListing
  , baPages    :: [K.Page]
  }

-- | The browse page, with a link to switch between the archives and the
-- other pages, if any
renderBrowseAll :: Maybe T.Text -> BrowseAll -> ActM TL.Text
renderBrowseAll switch ba =
  renderView (frame K.loc_Tags) { frArchiveSwitch = switch } $ browseView switch ba

-- | Results of a query (see 'Kiwi.Controller.serveSearch')
data SearchResults = SearchResults
  { srLang :: K.Lang                  -- ^ the lang it was processed in
  , srQuery :: T.Text                 -- ^ also in the search field
  , srPages :: [(K.Page, Excerpt)]    -- ^ each one with an excerpt of its content
  , srMore :: Bool                    -- ^ other pages match but are not shown
  }

renderSearchResults :: SearchResults -> ActM TL.Text
renderSearchResults sr = renderView (frame K.loc_Search) { frQuery = srQuery sr } $ searchView sr

-- | Results of the search of a uid (see 'Kiwi.Controller.serveUidSearch')
data UidSearch = UidSearch
  { usQuery :: T.Text                        -- ^ in the search field
  , usUid :: T.Text
  , usPages :: [K.Page]                      -- ^ the pages with this uid
  , usFiles :: [(K.SourceName, FilePath)]    -- ^ the files with this uid: source, name
  , usLinking :: [K.Page]                    -- ^ the pages linking it
  }

renderUidSearch :: UidSearch -> ActM TL.Text
renderUidSearch us = renderView (frame K.loc_Search) { frQuery = usQuery us } $ uidSearchView us

-- | Lists source by source
type BySource a = [(K.SourceName, [a])]

-- | What the doctor page shows, source by source
data Doctor = Doctor
  { drErrors :: BySource (FilePath, T.Text)    -- ^ the files not loaded: path, reason
  , drBroken :: BySource (K.Page, [T.Text])    -- ^ the pages with broken links, with these links
  , drUnlinked :: BySource (FilePath, T.Text)  -- ^ the files that no page links: path, uid
  }

renderDoctor :: Doctor -> ActM TL.Text
renderDoctor dr = renderView (frame K.loc_Doctor) $ doctorView dr

-- | A key of a field on the metadata page
data MetaEntry = MetaEntry { metaLabel :: T.Text  -- ^ as displayed
                           , metaCopy  :: T.Text  -- ^ the copied text
                           , metaLink  :: T.Text  -- ^ to browse its pages
                           , metaCount :: Int     -- ^ number of pages
                           }

-- | A field on the metadata page
data MetaFieldView = MetaFieldView
  { mfField :: K.MetaField
  , mfLink :: Maybe T.Text          -- ^ to the pages having it, if any
  , mfDescription :: Maybe T.Text   -- ^ if any
  , mfKeys :: Forest MetaEntry      -- ^ its keys with their sub-keys (sub-tags)
  }

-- | Metadata of the pages, by source; for the admins, a link to the
-- metadata editor
renderMetadata :: BySource MetaFieldView -> ActM TL.Text
renderMetadata sources = renderView (frame K.loc_Metadata) $ metadataView sources

-- | The metadata editor (admins): the script, the result of its last run or
-- check, if any (an error, or what it did), then the syntax of the scripts
renderMetadataEditor :: T.Text -> Maybe (Either T.Text [T.Text]) -> Either String PD.Pandoc ->
                        ActM TL.Text
renderMetadataEditor script result guide =
  renderView (frame K.loc_MetadataEditor) { frActions = NoActions } $ div_ [class_ "metadata-editor"] $ do
    h1_ [class_ "page-title"] $ locText K.loc_MetadataEditor
    forM_ result $ \r -> case r of
      Left err -> pre_ [class_ "script-result script-error"] $ toHtml err
      Right ls -> pre_ [class_ "script-result"] $ toHtml $ T.unlines ls
    form_ [action_ "/metadata-editor", method_ "post", class_ "metadata-script"] $ do
      p_ [class_ "help"] $ locText K.loc_MetaScriptHelp
      -- the browser drops a newline at the start of a textarea
      textarea_ [name_ "script", rows_ "14", spellcheck_ "false"] $ toHtml ("\n" <> script)
      div_ [class_ "buttons"] $ do
        button_ [type_ "submit", name_ "action", value_ "check"] $ locText K.loc_Check
        button_ [type_ "submit", name_ "action", value_ "apply"] $ locText K.loc_Apply
    -- links of embedded documents are not relative to any source
    case guide of
      Right doc -> div_ [class_ "document"] $ fromHtml $ writeHtml5 (const $ Just Nothing) doc
      Left err -> pre_ [class_ "script-error"] $ toHtml err

-- | A login, after a failed one or not
data LoginAttempt = FirstAttempt | FailedAttempt

-- | Login form, with an error message after a failed attempt
renderLoginForm :: LoginAttempt -> ActM TL.Text
renderLoginForm attempt = renderView (frame K.loc_Login) $ loginView attempt

-- | A page of an error, its title alone (one of the locales)
errorPage :: (K.Locales -> T.Text) -> ActM TL.Text
errorPage title = renderView (frame title) $ h1_ $ locText title

renderNotFound :: ActM TL.Text
renderNotFound = errorPage K.loc_NotFound

-- | Invalid request, with the reason
renderBadRequest :: T.Text -> ActM TL.Text
renderBadRequest err = renderView (frame K.loc_BadRequest) $ do
  h1_ $ locText K.loc_BadRequest
  p_ $ toHtml err

renderForbidden :: ActM TL.Text
renderForbidden = errorPage K.loc_Forbidden

-- | An error of the server: its cause is in the logs, not on the page
renderServerError :: ActM TL.Text
renderServerError = errorPage K.loc_ServerError


-- * Layout

-- | The theme is app.css and app.js, they load the other files they need
layout :: Frame -> View () -> View ()
layout fr content = do
  loc <- askLoc
  doctype_
  html_ [lang_ (K.loc_LangCode loc)] $ do
    head_ $ do
      meta_ [charset_ "utf-8"]
      meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
      meta_ [name_ "description", content_ "Kiwi is a powerful personal wiki system"]
      title_ $ toHtml $ frTitle fr loc
      link_ [rel_ "icon", href_ "/static/favicon.ico"]
      -- the markdown editor (EasyMDE) runs before app.js, which uses it; its
      -- styles come first, the theme overrides them
      when (frEditor fr) $ do
        link_ [rel_ "stylesheet", href_ "/static/vendor/easymde.min.css"]
        script_ [src_ "/static/vendor/easymde.min.js", defer_ ""] T.empty
      link_ [rel_ "stylesheet", href_ "/static/css/app.css"]
      script_ [type_ "module", src_ "/static/js/app.js"] T.empty
    -- the account first (in the top right corner, fixed by the theme, or
    -- above the navigation bar on narrow screens), the table of contents
    -- after the column: the keyboard reaches the navigation bar before it
    -- (its place is fixed by the theme)
    body_ $ do
      loginBox
      div_ [class_ "layout"] $ do
        navigation fr
        main_ [class_ "page-content"] content
      forM_ (frToc fr) toc
      footer fr


navigation :: Frame -> View ()
navigation fr = do
  loc <- askLoc
  ctx <- asks ctxContext
  admin <- asks ctxIsAdmin
  canEdit <- asks ctxCanEdit
  -- a new page in the source of the page, else in the only source of the
  -- context (or the only one where the user can create), else the choice
  -- of the source
  creatable <- asks ctxCreatable
  let newPage sourceM = unless (null creatable) $
        a_ [ href_ (newPageTarget sourceM), class_ "icon new-page"
           , title_ (K.loc_NewPage loc) ] $ icon "new"
      newPageTarget sourceM = case sourceM of
        Just s | s `elem` creatable -> Url.newPageUrl s
        _ -> let inCtx = K.contextSources ctx
                 candidates = if S.null inCtx then creatable else filter (`S.member` inCtx) creatable
             in case candidates of
                  [s] -> Url.newPageUrl s
                  _ -> "/new"
      reload = iconButton "reload" (K.loc_Reload loc) (actionAlerts loc) "reload"
  nav_ [class_ "top-nav"] $ do
    a_ [ href_ (Url.inContext ctx "/browse"), class_ "icon"
       , title_ (K.loc_Tags loc) ] $ icon "tags"
    div_ [class_ "nav-actions"] $ do
      case frActions fr of
        PageActions p canWrite -> do
          let (source, pId) = K.pageUID p
          when canWrite $
            a_ [ href_ (Url.editUrl $ K.pageUID p), class_ "icon edit-page"
               , title_ (K.loc_EditPage loc) ] $ icon "edit"
          -- without editor in the config, the local edition is disabled
          when (admin && canEdit) $
            iconButton "edit-locally" (K.loc_EditLocally loc)
              ([data_ "page-source" source, data_ "page-id" pId] <> actionAlerts loc) "edit-local"
          when (admin || canWrite) $ copyButton (K.loc_CopyLink loc) (cmLink p)
          when admin reload
        ReloadAction -> when admin reload
        NoActions -> mempty
      case frActions fr of
        PageActions p _ -> newPage (Just $ fst $ K.pageUID p)
        ReloadAction -> newPage Nothing
        NoActions -> mempty
      searchForm [] (frQuery fr)

-- | Texts of the alerts shown by app.js when an action fails
actionAlerts :: K.Locales -> [Attributes]
actionAlerts loc = [ data_ "error-session" (K.loc_ActionSession loc)
                   , data_ "error-forbidden" (K.loc_ActionForbidden loc)
                   , data_ "error-failed" (K.loc_ActionFailed loc) ]

-- | Field of the message added to the commit of a change, with its value
commitMessageField :: T.Text -> View ()
commitMessageField value = do
  loc <- askLoc
  input_ $ [ type_ "text", name_ "message", class_ "commit-message", maxlength_ "2000"
           , placeholder_ (K.loc_CommitMessage loc), title_ (K.loc_CommitMessage loc)
           , ariaLabel (K.loc_CommitMessage loc) ] ++
           [ value_ value | not (T.null value) ]

-- | Data for app.js, as JSON in a script element of this id (a block of
-- data, never run): no "<", so that no value can end the element
jsonScript :: (Monad m, A.ToJSON a) => T.Text -> a -> HtmlT m ()
jsonScript ident v = script_ [type_ "application/json", id_ ident] $
  T.replace "<" "\\u003c" $ TL.toStrict $ TLE.decodeUtf8 $ A.encode v

-- | CommonMark link to the page, by its uid, to paste in another page of its
-- source (see 'cmLinkTo': a valid uid needs no angle brackets)
cmLink :: K.Page -> T.Text
cmLink p = cmLinkTo (K.pageTitle p) ("page:" <> snd (K.pageUID p))

-- | CommonMark link to a file of the source, by its uid, with its name
-- without uid as text ("[cake.jpg](file:K3M9QW2TZ1)")
cmFileLink :: FilePath -> T.Text -> T.Text
cmFileLink path uid = cmLinkTo (T.pack $ servedName $ FP.takeFileName path) ("file:" <> uid)

-- | What the editor inserts for a file of the source (see 'cmFileLink'):
-- the image itself for an image ("![cake.jpg](file:K3M9QW2TZ1)")
insertFileLink :: FilePath -> T.Text -> T.Text
insertFileLink path uid = (if isImagePath path then "!" else "") <> cmFileLink path uid

-- | CommonMark link with this text and target (that needs no angle
-- brackets). The brackets of the text are escaped (and the backslashes,
-- which would escape them).
cmLinkTo :: T.Text -> T.Text -> T.Text
cmLinkTo text target = T.concat ["[", escapeChars "[]\\" text, "](", target, ")"]


-- | Links to the metadata and the doctor, out of the navigation context
-- except the archive mode, to switch between the archives and the other
-- pages (when the user can read archives, or is in the archives), then to
-- the documentation, in new tabs
footer :: Frame -> View ()
footer fr = do
  loc <- askLoc
  ctx <- asks ctxContext
  archives <- asks ctxArchives
  let metaCtx = ctx { K.contextSources = S.empty }
      archive = K.contextArchive ctx
      switch = fromMaybe (Url.inContext ctx { K.contextArchive = not archive } "/browse")
                         (frArchiveSwitch fr)
  footer_ [class_ "site-footer"] $ do
    forM_ [ (K.loc_Metadata loc, Url.inContext metaCtx "/metadata")
          , (K.loc_Doctor loc, Url.inContext metaCtx "/doctor") ] $ \(label, target) ->
      a_ [href_ target] $ toHtml label
    when (archives || archive) $
      a_ [href_ switch, class_ "archive-switch"] $
        locText $ if archive then K.loc_LeaveArchives else K.loc_Archives
    forM_ [("README", "/readme"), ("CommonMark", "/commonmark") :: (T.Text, T.Text)] $ \(label, target) ->
      a_ [href_ target, target_ "_blank", rel_ "noopener"] $ toHtml label


loginBox :: View ()
loginBox = do
  user <- asks ctxLogin
  div_ [class_ "layout-login"] $ case user of
    Just u -> do
      span_ [class_ "username"] $ toHtml u
      form_ [action_ "/logout", method_ "post"] $ do
        loc <- askLoc
        button_ [type_ "submit", class_ "icon logout", title_ (K.loc_Logout loc)] $
          icon "logout"
    Nothing -> a_ [href_ "/login", class_ "login"] $ locText K.loc_Login


-- | The search is done in the navigation context. The field has the given
-- query, and these attributes in more.
searchForm :: [Attributes] -> T.Text -> View ()
searchForm attrs query = do
  loc <- askLoc
  ctx <- asks ctxContext
  form_ [action_ "/search", method_ "get", class_ "search"] $ do
    input_ $ [ name_ "query", type_ "search"
             , if T.null query then mempty else value_ query
             , placeholder_ (K.loc_Search loc), ariaLabel (K.loc_Search loc) ] ++ attrs
    forM_ (Url.contextParams ctx) $ \(n, v) -> input_ [type_ "hidden", name_ n, value_ v]


-- | The headings of the table of contents of the document (levels 1&2), when
-- it has one: with the setting "auto", only for documents with many headings
tocHeadings :: PD.Pandoc -> View [(Int, T.Text, T.Text)]
tocHeadings doc = do
  setting <- asks ctxToc
  return $ case setting of
    K.TocOn   -> headings
    K.TocAuto | length headings > 5 -> headings
    _ -> []
  where
    headings = PW.query heading doc
    heading (PD.Header lvl (ident, _, _) ils)
      | lvl <= 2, not (T.null ident) = [(lvl, ident, inlinesText ils)]
    heading _ = []

-- | Table of contents of the document, beside the column (wide screens, see
-- 'tocInline' for the others)
toc :: PD.Pandoc -> View ()
toc doc = do
  loc <- askLoc
  headings <- tocHeadings doc
  unless (null headings) $
    nav_ [class_ "toc", ariaLabel (K.loc_Contents loc)] $
      tocList headings

-- | The same table of contents, folded, above the document: the theme shows
-- it when there is no room beside the column for 'toc'
tocInline :: PD.Pandoc -> View ()
tocInline doc = do
  loc <- askLoc
  headings <- tocHeadings doc
  unless (null headings) $
    details_ [class_ "toc-inline"] $ do
      summary_ $ locText K.loc_Contents
      nav_ [ariaLabel (K.loc_Contents loc)] $ tocList headings

-- | Nested lists : a heading contains the following deeper headings
tocList :: Monad m => [(Int, T.Text, T.Text)] -> HtmlT m ()
tocList hs = unless (null hs) $ ul_ $ go hs
  where
    go [] = mempty
    go ((lvl, ident, label) : rest) =
      let (sub, next) = span (\(l, _, _) -> l > lvl) rest
      in li_ (a_ [href_ ("#" <> ident)] (toHtml label) <> tocList sub) <> go next


-- * Views

-- | A page. With the write right, its document has the URL of its editor,
-- to edit it from one of its blocks (see 'Kiwi.HtmlWriter.lineKey').
pageView :: PageView -> View ()
pageView (PageView p canWrite doc findPage backlinks related keywords) = do
  loc <- askLoc
  ctx <- asks ctxContext
  sources <- asks ctxSources
  let pageItem pg mark = pageAnchor pg $ mark >> toHtml (K.pageTitle pg)
      sourceMark pg = class_ (sourceClass sources $ fst $ K.pageUID pg)
      contextReq = Browse.sourcesReq $ K.contextSources ctx
      browseLink f k = Browse.browseUrl ctx $ Browse.addToReq contextReq (f, k)
  div_ [class_ "page-view"] $ do
    contextBar [fst $ K.pageUID p]
      (linksList "tags-list" [ (prettyTag t, browseLink K.FieldTag (K.KeyText t))
                             | t <- K.pageTags p ])
    h1_ [class_ "page-title", pageLang] $ toHtml $ K.pageTitle p
    -- metadata: the summary (plain text, in the lang of the page), then the
    -- custom metadata as a two-column table: the names of the fields (links to
    -- the pages having them), then their values
    unless (isNothing (K.pageSummary p) && null (K.pageCustomMeta p)) $
      fieldset_ [class_ "flex page-meta"] $ do
        forM_ (K.pageSummary p) $ \s -> p_ [class_ "page-summary", pageLang] $ toHtml s
        unless (null $ K.pageCustomMeta p) $
          dl_ [class_ "page-meta-list"] $ forM_ (K.pageCustomMeta p) $ \cmd -> do
            dt_ $ a_ [ class_ "field", title_ (K.loc_PagesWithField loc)
                     , href_ $ Browse.browseUrl ctx $ Browse.addFieldToReq contextReq
                                                        (K.FieldCustom $ K.cmdName cmd) ] $
              toHtml $ K.cmdName cmd
            dd_ $ sequence_ $ intersperse " "
              [ link (K.showValue k, browseLink (K.FieldCustom $ K.cmdName cmd) k)
              | k <- K.cmdKeys cmd ]
    tocInline doc
    div_ ([class_ "document", pageLang] ++
          if canWrite then [ data_ "edit-url" (Url.editUrl $ K.pageUID p)
                           , data_ "edit-title" (K.loc_EditBlock loc) ] else []) $
      fromHtml $ writeHtml5 findPage $ linksInContext ctx doc
    -- the backlinks, each one marked by an icon, then the related pages (see
    -- "Kiwi.Related"), in one list, each one with the mark of its source
    unless (null backlinks && null related) $
      fieldset_ [class_ "flex related"] $ do
        legend_ $ locText K.loc_RelatedPages
        ul_ [class_ "flex-hz pages-list related"] $ do
          forM_ backlinks $ \pg -> li_ [class_ "backlink", sourceMark pg] $ pageItem pg $
            img_ [ src_ "/static/images/backlink.svg", class_ "backlink"
                 , alt_ (K.loc_Backlink loc), title_ (K.loc_Backlink loc) ]
          forM_ related $ \pg -> li_ [sourceMark pg] $ pageItem pg mempty
    -- the keywords (see "Kiwi.Keywords"), the best first, each one a search of
    -- the pages having it, in the lang of the page
    unless (null keywords) $
      fieldset_ [class_ "flex keywords"] $ do
        legend_ $ locText K.loc_Keywords
        ul_ [class_ "flex-hz keywords", pageLang] $ forM_ keywords $ \k ->
          li_ $ a_ [href_ $ Url.searchUrl ctx (K.langCode (K.pageLang p) <> ":" <> k)] $ toHtml k
  where
    -- the title and the document are in the lang of the page, the rest in
    -- the lang of the interface
    pageLang = lang_ $ K.langCode $ K.pageLang p


-- | What the editor writes: a page (with the hashes of its header and its
-- body, and whether the user can delete it), or a new page of a source
data EditTarget = EditPage EditedPage
                | NewPage K.SourceName (Maybe NewPlace)  -- ^ the choice of its file, for an admin

-- | A page in the editor
data EditedPage = EditedPage
  { epPage :: K.Page
  , epMetaHash :: T.Text  -- ^ hash of its header, as read
  , epBodyHash :: T.Text  -- ^ hash of its body, as read
  , epCanDelete :: Bool   -- ^ the user can delete it (admin right)
  }

-- | The choice of the file of a new page, for an admin (see 'placeFields'):
-- the folders of the source that hold pages (from its top, parents
-- included), and whether kiwi chooses folders there (new-page-auto-location)
data NewPlace = NewPlace { npFolders :: [T.Text], npAuto :: Bool }

-- | The editor of a page, or the form of a new page (see 'Editor'): a form with the header in a text area, and the body in
-- another one, turned into a markdown editor by app.js, with the texts of
-- its buttons and messages, the field of the message of the commit, and,
-- for a new page and an admin, the fields of its file (see 'placeFields').
-- The id and the hashes are empty for a new page. The link to the deletion
-- of the page needs the admin right on it. Below the body, the frame of the files (see
-- 'editorFiles').
editorView :: Editor -> View ()
editorView (Editor target meta body line vocabulary files) = do
  loc <- askLoc
  form_ ([ class_ formClass, method_ "post", action_ action
         , data_ "page-url" back, data_ "line" (tshow line)
         , data_ "error-conflict" (K.loc_SaveConflict loc)
         , data_ "error-invalid" (K.loc_SaveInvalid loc)
         , data_ "warning-ignored" (K.loc_SaveIgnored loc)
         , data_ "new-value" (K.loc_NewMetaValue loc) ] ++
         [ data_ ("button-" <> name) label | (name, label) <- K.loc_EditorButtons loc ] ++
         actionAlerts loc) $ do
    h1_ [class_ "page-title"] $ case target of
      EditPage e -> do
        span_ [class_ "editing"] $ toHtml (K.loc_Editing loc <> K.loc_Colon loc) <> " "
        toHtml (K.pageTitle $ epPage e)
      NewPage _ _ -> do
        span_ [class_ "editing"] $ toHtml (K.loc_NewPageIn loc) <> " "
        toHtml source
    input_ [type_ "hidden", name_ "source", value_ source]
    input_ [type_ "hidden", name_ "id", value_ pId]
    input_ [type_ "hidden", name_ "meta-hash", value_ metaHash]
    input_ [type_ "hidden", name_ "body-hash", value_ bodyHash]
    -- the browser drops a newline at the start of a textarea
    label_ [class_ "editor-label", for_ "editor-meta"] $ locText K.loc_EditorMeta
    textarea_ [ id_ "editor-meta", name_ "meta", class_ "editor-meta", spellcheck_ "false"
              , rows_ (tshow $ max 3 (length (T.lines meta) + 1)) ] $ toHtml ("\n" <> meta)
    jsonScript "meta-vocabulary" (vocabularyJson vocabulary)
    label_ [class_ "editor-label", for_ "editor-body"] $ locText K.loc_EditorBody
    textarea_ [id_ "editor-body", name_ "body", class_ "editor-text", rows_ "30"] $ toHtml ("\n" <> body)
    editorFiles files
    case target of
      NewPage _ (Just place) -> placeFields place
      _ -> mempty
    div_ [class_ "editor-actions"] $ do
      commitMessageField ""
      button_ [type_ "submit", class_ "save"] $ locText K.loc_Save
      a_ [href_ back, class_ "cancel"] $ locText K.loc_Cancel
    case target of
      EditPage e | epCanDelete e ->
        div_ [class_ "editor-delete"] $
          a_ [href_ (Url.deleteUrl $ K.pageUID $ epPage e), class_ "delete-page"] $ locText K.loc_DeletePage
      _ -> mempty
  where
    (isNew, (source, pId), (metaHash, bodyHash), back, action) = case target of
      EditPage e -> (False, K.pageUID (epPage e), (epMetaHash e, epBodyHash e), Url.pageUrl (epPage e), "/save-page")
      NewPage s _ -> (True, (s, ""), ("", ""), "/", "/create-page")
    formClass = if isNew then "page-editor new-page" else "page-editor"

-- | The folder and the name of the file of a new page, for an admin (see
-- 'NewPlace'), below its body: empty, INBOX and the title. The folders of
-- the source are given to app.js (suggestions) in #page-folders; the Auto
-- button (app.js, /suggest-path) fills the folder with the choice of kiwi.
placeFields :: NewPlace -> View ()
placeFields place = do
  loc <- askLoc
  fieldset_ [class_ "page-place"] $ do
    legend_ $ locText K.loc_PagePlace
    div_ [class_ "page-folder-line"] $ do
      input_ [ type_ "text", name_ "folder", class_ "page-folder", maxlength_ "400"
             , autocomplete_ "off", spellcheck_ "false"
             , placeholder_ (K.loc_PageFolder loc), title_ (K.loc_PageFolder loc) ]
      when (npAuto place) $
        button_ [type_ "button", class_ "page-folder-auto", title_ (K.loc_PageFolderAutoTitle loc)] $
          locText K.loc_PageFolderAuto
    input_ [ type_ "text", name_ "name", class_ "page-name", maxlength_ "100"
           , autocomplete_ "off"
           , placeholder_ (K.loc_PageName loc), title_ (K.loc_PageName loc) ]
    jsonScript "page-folders" (npFolders place)

-- | The files of the editor (app.js shows the frame, which needs the markdown
-- editor), folded when the page links none: those that the page links (uid,
-- path in the source), each one with the text that its button inserts in the
-- body ('insertFileLink'), then those sent from this editor, added by app.js
-- (which unfolds the frame). The file field has no name: the form does not
-- send it.
editorFiles :: [(T.Text, FP.FilePath)] -> View ()
editorFiles files = do
  loc <- askLoc
  details_ ([ class_ "editor-files", hidden_ ""
            , data_ "insert" (K.loc_InsertFile loc), data_ "delete" (K.loc_Delete loc)
            , data_ "error-too-large" (K.loc_FileTooLarge loc)
            , data_ "error-refused" (K.loc_FileRefused loc) ] ++ [open_ "" | not (null files)]) $ do
    summary_ $ locText K.loc_EditorFiles
    ul_ [class_ "editor-files-list"] $ forM_ files $ \(uid, path) ->
      li_ [data_ "uid" uid, data_ "link" (insertFileLink path uid)] $ do
        span_ [class_ "file-name"] $ toHtml $ servedName $ FP.takeFileName path
        button_ [type_ "button", class_ "insert-file"] $ locText K.loc_InsertFile
    div_ [class_ "editor-files-send"] $ do
      button_ [type_ "button", class_ "attach-files"] $ locText K.loc_AttachFiles
      input_ [type_ "file", multiple_ "", class_ "file-input", hidden_ ""]
      span_ [class_ "editor-files-help"] $ locText K.loc_EditorFilesHelp

-- | What the editor of a header proposes for a key (see 'editorView'): its
-- values, the rights that can follow a value after a ":" (access), and its
-- description
data VocabularyEntry = VocabularyEntry
  { vocKey :: T.Text
  , vocValues :: [T.Text]
  , vocRights :: [T.Text]
  , vocDescription :: Maybe T.Text
  }

-- | The vocabulary as JSON, for app.js (see 'jsonScript')
vocabularyJson :: [VocabularyEntry] -> A.Value
vocabularyJson entries = A.toJSON
  [ A.object $ [ "key" A..= vocKey e, "values" A..= vocValues e ]
               ++ [ "rights" A..= vocRights e | not (null $ vocRights e) ]
               ++ [ "description" A..= d | Just d <- [vocDescription e] ]
  | e <- entries ]

-- | What the confirmation of the deletion of a page shows
data DeleteForm = DeleteForm
  { dfPage :: K.Page
  , dfHash :: T.Text                 -- ^ of the file of the page, as read
  , dfPath :: Maybe FP.FilePath      -- ^ of the file, from the top of the source (admins)
  , dfBacklinks :: [K.Page]          -- ^ the pages linking to it, that the user can read
  , dfFiles :: [(T.Text, T.Text)]    -- ^ the files that only this page links: uid, name
  , dfError :: Maybe T.Text          -- ^ failure of the deletion asked
  , dfMessage :: T.Text              -- ^ of the commit
  , dfDeleteFiles :: Bool            -- ^ delete the files too
  }

-- | Confirmation of the deletion of a page (see 'DeleteForm'): a form that
-- needs no script, sent to /delete-page
renderDeletePage :: DeleteForm -> ActM TL.Text
renderDeletePage df =
  renderView (frame title) { frActions = NoActions } $
    form_ [class_ "delete-page", method_ "post", action_ "/delete-page"] $ do
      loc <- askLoc
      h1_ [class_ "page-title"] $ do
        span_ [class_ "editing"] $ toHtml (K.loc_Deleting loc <> K.loc_Colon loc) <> " "
        a_ [href_ (Url.pageUrl p)] $ toHtml (K.pageTitle p)
      forM_ (dfError df) $ \e -> p_ [class_ "delete-error"] $ toHtml e
      forM_ (dfPath df) $ \path -> p_ [class_ "delete-path"] $ code_ $ toHtml $ source <> "/" <> T.pack path
      p_ [class_ "help"] $ locText K.loc_DeleteHelp
      unless (null $ dfBacklinks df) $ do
        p_ $ locText K.loc_DeleteBacklinks
        ul_ $ forM_ (dfBacklinks df) $ \b -> li_ $ a_ [href_ (Url.pageUrl b)] $ toHtml (K.pageTitle b)
      unless (null $ dfFiles df) $ do
        p_ $ locText K.loc_DeleteFiles
        ul_ $ forM_ (dfFiles df) $ \(_, name) -> li_ $ code_ $ toHtml name
        forM_ (dfFiles df) $ \(u, _) -> input_ [type_ "hidden", name_ "file", value_ u]
        p_ $ label_ $ do
          input_ $ [type_ "checkbox", name_ "delete-files", value_ "yes"] ++
                   [checked_ | dfDeleteFiles df]
          " " <> locText K.loc_DeleteFilesToo
      input_ [type_ "hidden", name_ "source", value_ source]
      input_ [type_ "hidden", name_ "id", value_ pId]
      input_ [type_ "hidden", name_ "hash", value_ (dfHash df)]
      div_ [class_ "editor-actions"] $ do
        commitMessageField (dfMessage df)
        button_ [type_ "submit", class_ "delete"] $ locText K.loc_Delete
        a_ [href_ (Url.editUrl $ K.pageUID p), class_ "cancel"] $ locText K.loc_Cancel
  where
    p = dfPage df
    (source, pId) = K.pageUID p
    title loc = K.loc_Deleting loc <> K.loc_Colon loc <> " " <> K.pageTitle p

browseView :: Maybe T.Text -> BrowseAll -> View ()
browseView switch (BrowseAll toggles allSources menu filters listing pages) = do
  loc <- askLoc
  archive <- asks (K.contextArchive . ctxContext)
  let pagesLegend = case listing of
        RecentPages -> K.loc_RecentPages loc
        AllPages    -> K.loc_PagesList loc
      -- a key with these attributes more
      toggleItem attrs t
        | toggleSelected t = li_ (class_ "selected" : attrs) $
            a_ [href_ (toggleTarget t), title_ (K.loc_RemoveFilter loc)] $
              toHtml (toggleLabel t)
        | otherwise = li_ attrs $ link (toggleLabel t, toggleTarget t)
  sources <- asks ctxSources
  let mark s = class_ (sourceClass sources s)
      -- a mark of the source (see 'sourceClass') on each source and on
      -- each page
      pageMark pg = [mark $ fst $ K.pageUID pg]
  div_ [class_ "tags-page"] $ do
    -- the sources of the pages, even a single one (toggling it would change
    -- nothing, but it is the legend of the marks of the pages), after a
    -- folder that selects them all (the filters kept), and the archive mode,
    -- with a link to leave it (the link to the archives is in the footer)
    unless (null sourceToggles && not archive) $
      div_ [class_ "sources-selection"] $ do
        unless (null sourceToggles) $
          ul_ [class_ "flex-hz sources-list"] $ do
            li_ [class_ "all-sources"] $
              a_ [href_ allSources, title_ (K.loc_AllSources loc), ariaLabel (K.loc_AllSources loc)] mempty
            forM_ sourceToggles $ \t -> toggleItem [mark $ toggleLabel t] t
        when archive $ forM_ switch $ \target ->
          a_ [href_ target, class_ "archive-switch active", title_ (K.loc_LeaveArchives loc)] $
            toHtml $ K.loc_Archives loc <> " ×"
    unless (null filters) $
      div_ [class_ "filters-selection"] $ fieldset (K.loc_FiltersList loc) $
        ul_ [class_ "flex-hz filters-list"] $ forM_ filters $ \(f, label, target) ->
          li_ $ a_ [href_ target, title_ (K.loc_RemoveFilter loc)] $ case label of
            Nothing -> toHtml (fieldName loc f) <> " ×"
            Just l  -> do
              unless (f == K.FieldTag) $ toHtml (fieldName loc f <> K.loc_Colon loc) <> " "
              toHtml l <> " ×"
    unless (null tags) $
      div_ [class_ "tags-selection"] $
        fieldset (K.loc_TagsList loc) $ linksList "tags-list" tags
    -- the name of a field is a link to the pages having it
    unless (null customs) $
      div_ [class_ "custom-meta-selection"] $ forM_ customs $ \(field, fieldLink, keys) ->
        fieldsetWith (maybe (toHtml field)
                            (\l -> a_ [href_ l, title_ (K.loc_PagesWithField loc)] $ toHtml field)
                            fieldLink) $
          linksList "custom-meta-list" keys
    unless (null pages) $
      div_ [class_ "results"] $
        fieldset pagesLegend $ pagesList "pages-list" pageMark pages
  where
    sourceToggles = fromMaybe [] $ lookup K.FieldSource toggles
    tags = concat [ keys | (K.FieldTag, _, keys) <- menu ]
    customs = [ (n, l, keys) | (K.FieldCustom n, l, keys) <- menu, not (null keys) ]
    fieldset :: T.Text -> View () -> View ()
    fieldset = fieldsetWith . toHtml
    fieldsetWith :: View () -> View () -> View ()
    fieldsetWith legend content = fieldset_ [class_ "flex"] $ do
      legend_ legend
      content


-- | The results of the query, with their number (a single result is
-- displayed directly, see 'Kiwi.Controller.serveSearch'), and a line after
-- them when other pages match but are not shown
searchView :: SearchResults -> View ()
searchView (SearchResults lang query pages more) = do
  loc <- askLoc
  ctx <- asks ctxContext
  sources <- asks ctxSources
  let searched = unless (T.null $ T.strip query) $
        p_ [class_ "search-query"] $ do
          toHtml $ T.concat [ K.loc_SearchQuery loc, " [", K.langName lang, "]"
                            , K.loc_Colon loc, " " ]
          strong_ $ toHtml query
  div_ [class_ "search-results-page"] $ do
    contextBar (S.toList $ K.contextSources ctx) mempty
    case pages of
      [] -> do
        h1_ $ locText K.loc_SearchNothing
        searched
        searchForm [autofocus_] query
      _ -> do
        h1_ $ toHtml $ T.concat [tshow (length pages), " ", K.loc_SearchResults loc]
        searched
        -- one result by line, a single link: the title, then the summary of
        -- the page and the excerpt, in the lang of the page, with the words of
        -- the query in bold in the excerpt
        ul_ [class_ "results"] $ forM_ pages $ \(pg, fragments) ->
          li_ $ a_ [href_ $ Url.inContext ctx $ Url.pageUrl pg] $ do
            span_ [class_ "title"] $ toHtml $ K.pageTitle pg
            -- the source, with its mark (see 'sourceClass')
            let source = fst $ K.pageUID pg
            span_ [class_ "source", class_ (sourceClass sources source)] $ toHtml source
            forM_ (K.pageSummary pg) $ \s ->
              p_ [class_ "summary", lang_ (K.langCode $ K.pageLang pg)] $ toHtml s
            unless (null fragments) $
              p_ [class_ "excerpt", lang_ (K.langCode $ K.pageLang pg)] $
                sequence_ $ intersperse " "
                  [ if hit then strong_ (toHtml t) else toHtml t | (t, hit) <- fragments ]
        when more $ p_ [class_ "search-more"] $ locText K.loc_SearchMore


-- | The pages with the uid, the files with the uid, then the pages linking
-- it, each one with its source, in the style of the search results
uidSearchView :: UidSearch -> View ()
uidSearchView (UidSearch _ uid pages files linking) = do
  ctx <- asks ctxContext
  let pageResult p = (K.pageTitle p, Url.inContext ctx $ Url.pageUrl p, fst $ K.pageUID p, summaryTitle p)
  div_ [class_ "search-results-page"] $ do
    contextBar (S.toList $ K.contextSources ctx) mempty
    h1_ $ toHtml $ "uid:" <> uid
    unless (null pages) $ do
      h2_ $ locText K.loc_UidPage
      results (map pageResult pages)
    unless (null files) $ do
      h2_ $ locText K.loc_UidFile
      -- in a new tab, as the links of the pages to the files that are not images
      results [ (T.pack name, T.concat ["/file/", Url.urlEncodeText s, "/", Url.urlEncodeText uid]
                , s, [target_ "_blank"])
              | (s, name) <- files ]
    h2_ $ locText K.loc_UidLinking
    if null linking
      then p_ $ locText K.loc_UidNothing
      else results (map pageResult linking)
  where
    results :: [(T.Text, T.Text, T.Text, [Attributes])] -> View ()
    results items = ul_ [class_ "results"] $ forM_ items $ \(label, url, source, attrs) ->
      li_ $ a_ ([href_ url] <> attrs) $ do
        span_ [class_ "title"] $ toHtml label
        p_ [class_ "excerpt"] $ toHtml source


-- | Bar of the navigation context, at the top of a page or of search results:
-- the sources, as selected on the browse page but without link, the archive
-- mode of the context, and some content (the tags of a page)
contextBar :: [T.Text] -> View () -> View ()
contextBar sources content = do
  archive <- asks (K.contextArchive . ctxContext)
  loc <- askLoc
  allSources <- asks ctxSources
  div_ [class_ "sources-selection"] $ do
    unless (null sources) $
      ul_ [class_ "flex-hz sources-list"] $ do
        li_ [class_ "all-sources"] $ span_ mempty
        forM_ sources $ \s ->
          li_ [class_ "selected", class_ (sourceClass allSources s)] $ span_ $ toHtml s
    when archive $
      span_ [class_ "archive-flag"] $ toHtml $ "[" <> K.loc_Archives loc <> "]"
    content


-- | The pages with broken links, each one with the ids of its broken links,
-- in a section by source
doctorView :: Doctor -> View ()
doctorView (Doctor errors broken unlinked) = do
  loc <- askLoc
  div_ [class_ "doctor-page"] $ do
    h1_ [class_ "page-title"] $ locText K.loc_Doctor
    -- the files that are not loaded (path in the pages folder, and reason),
    -- in a section by source: nothing at all without error
    unless (null errors) $ do
      h2_ $ locText K.loc_LoadErrors
      forM_ errors $ \(source, files) -> section_ $ do
        h3_ $ toHtml source
        ul_ [class_ "load-errors"] $ forM_ files $ \(path, reason) -> li_ $ do
          span_ [class_ "file"] $ toHtml path
          ul_ $ li_ $ toHtml reason
    h2_ $ locText K.loc_BrokenLinks
    if null broken
      then p_ $ locText K.loc_NoBrokenLink
      else forM_ broken $ \(source, pages) -> section_ $ do
        h3_ $ toHtml source
        ul_ [class_ "broken-links"] $ forM_ pages $ \(pg, targets) -> li_ $ do
          pageAnchor pg $ toHtml $ K.pageTitle pg
          ul_ $ forM_ targets $ li_ . toHtml
    -- the files that no page links (path from the top of the source), each
    -- one with a button copying a link to it: nothing at all without such a file
    unless (null unlinked) $ do
      h2_ $ locText K.loc_UnlinkedFiles
      forM_ unlinked $ \(source, files) -> section_ $ do
        h3_ $ toHtml source
        ul_ [class_ "unlinked-files"] $ forM_ files $ \(path, uid) -> li_ $ do
          span_ [class_ "file"] $ toHtml path
          copyButton (K.loc_CopyFileLink loc) (cmFileLink path uid)

-- | One section by source, one frame by field, one key by line, the sub-keys
-- in a nested list
metadataView :: BySource MetaFieldView -> View ()
metadataView sources = do
  loc <- askLoc
  admin <- asks ctxIsAdmin
  let entryTree (Node e children) = li_ $ do
        div_ [class_ "meta-entry"] $ do
          a_ [href_ (metaLink e), class_ "key"] $ toHtml $ metaLabel e
          span_ [class_ "count"] $ toHtml $ "(" <> tshow (metaCount e) <> ")"
          copyTextButton (K.loc_Copy loc) (metaCopy e)
        unless (null children) $ ul_ $ mapM_ entryTree children
  div_ [class_ "metadata-page"] $ do
    h1_ [class_ "page-title"] $ locText K.loc_Metadata
    when admin $ p_ [class_ "metadata-editor-link"] $
      a_ [href_ "/metadata-editor"] $ locText K.loc_OpenMetadataEditor
    forM_ sources $ \(source, fields) -> section_ $ do
      h2_ $ toHtml source
      -- the name of a custom field is a link to the pages having it, its
      -- description as title
      forM_ fields $ \(MetaFieldView field fieldLink descriptionM entries) ->
        fieldset_ [class_ "flex", class_ (fieldClass field)] $ do
          legend_ (maybe [] (\d -> [title_ d]) descriptionM) $ case fieldLink of
            Nothing -> toHtml $ fieldName loc field
            Just l  -> a_ [href_ l, class_ "key", title_ (K.loc_PagesWithField loc)] $
                         toHtml $ fieldName loc field
          ul_ [class_ "meta-list"] $ mapM_ entryTree entries
  where
    fieldClass K.FieldTag    = "tags-meta"
    fieldClass K.FieldLang   = "internal-meta"
    fieldClass K.FieldAccess = "internal-meta"
    fieldClass _             = "other-meta"


loginView :: LoginAttempt -> View ()
loginView attempt = do
  loc <- askLoc
  form_ [action_ "/login", method_ "post", class_ "login"] $ do
    case attempt of
      FailedAttempt -> p_ [class_ "login-error"] $ locText K.loc_LoginFailed
      FirstAttempt -> mempty
    input_ [ name_ "username", type_ "text", placeholder_ (K.loc_Username loc)
           , ariaLabel (K.loc_Username loc), autocomplete_ "username", autofocus_, required_ "" ]
    input_ [ name_ "password", type_ "password", placeholder_ (K.loc_Password loc)
           , ariaLabel (K.loc_Password loc), autocomplete_ "current-password", required_ "" ]
    button_ [type_ "submit"] $ locText K.loc_Login


-- * Helpers

-- | Horizontal list of links, nothing at all when there is no link
linksList :: Monad m => T.Text -> [(T.Text, T.Text)] -> HtmlT m ()
linksList cls links = unless (null links) $
  ul_ [class_ "flex-hz", class_ cls] $ mapM_ (li_ . link) links

-- | Name of a field, as displayed
fieldName :: K.Locales -> K.MetaField -> T.Text
fieldName loc f = case f of
  K.FieldTag      -> K.loc_Tags loc
  K.FieldLang     -> K.loc_Lang loc
  K.FieldAccess   -> K.loc_Access loc
  K.FieldCustom n -> n
  _               -> tshow f

-- | Link from (label, target)
link :: Monad m => (T.Text, T.Text) -> HtmlT m ()
link (label, target) = a_ [href_ target] $ toHtml label

-- | List of links to pages, in the navigation context, with their summary as
-- title, each item with the attributes given for its page
pagesList :: T.Text -> (K.Page -> [Attributes]) -> [K.Page] -> View ()
pagesList cls attrs pages = unless (null pages) $
  ul_ [class_ "flex-hz", class_ cls] $ forM_ pages $ \pg ->
    li_ (attrs pg) $ pageAnchor pg $ toHtml $ K.pageTitle pg

-- | Class of the mark of a source (a color of the theme): by its rank among
-- the sources of the kiwi (see 'ctxSources'), 6 marks
sourceClass :: [K.SourceName] -> K.SourceName -> T.Text
sourceClass sources s = "source-" <> tshow (maybe 0 (`mod` 6) $ elemIndex s sources)

-- | The summary of a page as title of its links, if any
summaryTitle :: K.Page -> [Attributes]
summaryTitle = maybe [] (\s -> [title_ s]) . K.pageSummary

-- | Link to a page, in the navigation context, with its summary as title
pageAnchor :: K.Page -> View () -> View ()
pageAnchor pg content = do
  ctx <- asks ctxContext
  a_ ([href_ $ Url.inContext ctx $ Url.pageUrl pg] ++ summaryTitle pg) content

-- | Button handled by app.js
iconButton :: Monad m => T.Text -> T.Text -> [Attributes] -> T.Text -> HtmlT m ()
iconButton cls label attrs name =
  button_ ([type_ "button", class_ ("icon " <> cls), title_ label] <> attrs) $
    icon name

-- | Button copying the text to the clipboard, handled by app.js
copyButton :: Monad m => T.Text -> T.Text -> HtmlT m ()
copyButton label txt = iconButton "copy" label [data_ "copy" txt] "copy-link"

-- | Copy button with a text glyph instead of the link icon, for a text that is
-- not a link
copyTextButton :: Monad m => T.Text -> T.Text -> HtmlT m ()
copyTextButton label txt =
  button_ [type_ "button", class_ "icon copy", title_ label, data_ "copy" txt] $
    span_ [class_ "glyph"] "\x29C9"

-- | Name of an element for the screen readers, when it shows no label
ariaLabel :: T.Text -> Attributes
ariaLabel = makeAttributes "aria-label"

-- | Image of an icon link or button, described by the title of its parent
icon :: Monad m => T.Text -> HtmlT m ()
icon name = img_ [src_ ("/static/images/" <> name <> ".svg"), alt_ ""]
