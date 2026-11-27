{-# LANGUAGE MultiWayIf #-}

module Kiwi.Controller
  ( servePage
  , serveBrowseAll
  , serveSearch
  , serveMetadata
  , serveMetaScript
  , serveMetadataEditor
  , serveDoctor
  , serveReadme
  , serveCommonMark
  , serveEditPage
  , serveEditor
  , serveSavePage
  , serveNewPageSources
  , serveNewPage
  , serveCreatePage
  , serveSuggestPath
  , serveDeletePage
  , serveDeleteRequest
  , serveNewFile
  , serveDeleteFile
  , servePreview
  , serveLogin
  , logUserIn
  , logUserOut
  , serveFile
  , serveNotFound
  , serveError
  , withLogin
  , withContext
  , withETag
  , ifAdmin
  , sameOrigin
  , getRestrictedDB
  , relatedOf
  , findPage
  , findFreshPage
  , textOrder
  , keyOrder
  , BrowseAll (..)    -- exported for tests
  , metaIndex         -- exported for tests
  ) where

import           Control.Concurrent (forkIO)
import           Control.Concurrent.MVar (modifyMVar_, readMVar)
import           Control.Exception (IOException, SomeException, fromException, try)
import           Control.Monad (forM_, unless)
import           Control.Monad.Reader
import           Crypto.Hash (SHA1, hashlazy)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import           Data.IORef (readIORef)
import           Data.Function (on)
import           Data.List (find, groupBy, isPrefixOf, sort, sortOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe, isJust, mapMaybe)
import           Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Time as Time
import qualified Data.Tree as Tree
import qualified Network.HTTP.Types as Net
import           Network.Mime (defaultMimeLookup)
import qualified System.Directory as D
import           System.Exit (ExitCode (..))
import qualified System.FilePath as FP
import qualified System.Process as Proc
import           Text.Read (readMaybe)
import qualified Text.Pandoc.Definition as PD
import qualified Network.Wai as Wai
import           Web.Scotty.Trans (ScottyException (..), formParam, queryParams, redirect,
                                   request, setHeader, status, html)
import qualified Web.Scotty.Trans as Scotty

import           Kiwi.Types (ActM)
import qualified Kiwi.Log as L
import qualified Kiwi.DefaultPages as DP
import qualified Kiwi.Edit as Edit
import           Kiwi.Meta (parseHeader)
import           Kiwi.Files (servedName)
import qualified Kiwi.Files as Files
import           Kiwi.Pandoc (pageDoc, newPageDoc, embeddedDoc)
import           Kiwi.Search (searchPages, queryTerms, queryLang, searchLang, stripAccents,
                              excerpt)
import           Kiwi.PagesDB (brokenLinks)
import qualified Kiwi.Types as K
import qualified Kiwi.MetaScript as MS
import qualified Kiwi.View as V
import qualified Kiwi.Write as Write
import qualified Kiwi.Auth as Auth
import qualified Kiwi.Browse as Browse
import qualified Kiwi.Related as Related
import qualified Kiwi.Tags as Tags
import qualified Kiwi.Url as Url
import           Kiwi.Utils (getDB, asksK, fastListDiff)
import qualified Kiwi.Utils as U
import qualified Utils.DocIndex as DI
import qualified Utils.DocIndex.Restricted as RDI

servePage :: K.PageUID -> ActM ()
servePage pgId = do
  db <- getRestrictedDB
  case findPage db pgId of
    Just p -> do
      -- the page was parsed when loaded, so this should not fail
      doc <- orRenderError (K.pageAbsoluteFSPath p) $ pageDoc (K.sourceFiles db) p
      level <- accessLevel p
      let backLinkPages = RDI.query (K.pagesIndex db) (U.qOnly K.FieldLink (K.pageUID p))
          -- links to the pages the user can not read are shown as broken
          findLinked = fmap K.pageSummary . findPage db
      related <- relatedOf db
      r <- V.renderPage findLinked p (maybe False (>= K.AccessWrite) level) doc
                        backLinkPages (related (S.fromList $ map K.pageUID backLinkPages) p)
                        (map K.keywordWord $ K.pageKeywords p)
      htmlETag db r
    Nothing -> serveNotFound

-- | The document, or a document telling that it can not be rendered
orRenderError :: FP.FilePath -> Either String PD.Pandoc -> ActM PD.Pandoc
orRenderError _ (Right doc) = return doc
orRenderError path (Left e) = do
  logMsg L.Warn $ T.pack $ concat ["unable to render ", path, " : ", e]
  return $ PD.Pandoc mempty [PD.Para [PD.Str "Unable to render this page."]]


-- | Issues of the content, among the pages the user can read, archived or not
-- according to the context (not in the sources context): the links to pages
-- that the user can not read (missing, or not readable), and the links to
-- files that are not in the source ("file:" followed by the target), as
-- displayed with the class kiwi-link-broken. Only in the sources where kiwi
-- writes (see 'K.SourceMode'), as the others can not be changed.
serveDoctor :: ActM ()
serveDoctor = do
  db <- getRestrictedDB
  let brokenPages = M.fromListWith (flip (++))
                      [ (K.pageUID pg, [snd uid]) | (pg, uid) <- brokenLinks $ K.pagesIndex db ]
      -- page by page, in the order of the file paths, so source by source
      -- the sources where kiwi writes only: the others can not be changed
      writable = U.isWritableSource db
      byPage = [ (pg, targets)
               | pg <- sortOn K.pageAbsoluteFSPath $ RDI.documentsList $ K.pagesIndex db
               , let source = fst $ K.pageUID pg
               , writable source
               , let targets = M.findWithDefault [] (K.pageUID pg) brokenPages ++
                               [ "file:" <> f | f <- K.pageFiles pg
                                              , M.notMember (source, f) (K.sourceFiles db) ]
               , not (null targets) ]
      bySource = [ (fst $ K.pageUID pg, pages)
                 | pages@((pg, _) : _) <- groupBy ((==) `on` (fst . K.pageUID . fst)) byPage ]
      -- the files that are not loaded, for admins only: their access is
      -- unknown, and they are in the archives or not
      errors = [ (s, [ (p, e) | (_, p, e) <- es ])
               | es@((s, _, _) : _) <- groupBy ((==) `on` (\(src, _, _) -> src))
                                               (K.loadErrors db)
               , writable s ]
  admin <- Auth.isAdmin
  -- the files that no page links, for admins only (the others can not know
  -- the pages that they can not read), archives included: they are not served
  unlinked <- if not admin then return [] else do
    full <- getDB
    let linked = S.fromList [ (fst $ K.pageUID pg, f)
                            | pg <- RDI.documentsList $ K.pagesIndex full, f <- K.pageFiles pg ]
    return [ (s, map snd fs)
           | fs@((s, _) : _) <- groupBy ((==) `on` fst)
               [ (s, (p, u)) | ((s, u), p) <- M.toList $ K.sourceFiles full
                        , writable s, S.notMember (s, u) linked ] ]
  r <- V.renderDoctor (if admin then sortOn (textOrder . fst) errors else [])
                      (sortOn (textOrder . fst) bySource)
                      (sortOn (textOrder . fst) [ (s, sort ps) | (s, ps) <- unlinked ])
  htmlETag db r


-- | README of kiwi, embedded in the binary
serveReadme :: ActM ()
serveReadme = serveEmbeddedDoc "README.md" False "README" DP.readmePage

-- | CommonMark cheatsheet, embedded in the binary
serveCommonMark :: ActM ()
serveCommonMark = serveEmbeddedDoc "CommonMark.md" True "CommonMark" DP.commonmarkDocPage

-- | A file embedded in kiwi, with or without metadata header. The title of
-- its header is displayed, the default title is only the one of the tab.
serveEmbeddedDoc :: FP.FilePath -> Bool -> T.Text -> BS.ByteString -> ActM ()
serveEmbeddedDoc name withHeader defaultTitle content = do
  let (titleM, docE) = case embeddedDoc name withHeader (TE.decodeUtf8Lenient content) of
        Right (t, d) -> (t, Right d)
        Left e       -> (Nothing, Left e)
  doc <- orRenderError name docE
  r <- V.renderDoc (fromMaybe defaultTitle titleM) titleM doc
  html r


-- | Metadata of the pages, by source (all the sources with pages visible to
-- the user, whatever the sources context, but in the archives or not): the
-- keys of the tags, langs, access groups (for admins), then custom fields in
-- alphabetical order. Each key has its number of pages, and a link to browse
-- them in its source.
serveMetadata :: ActM ()
serveMetadata = do
  db <- getRestrictedDB
  r <- metadataPage db
  htmlETag db r

-- | The metadata editor of the admins: GET, an empty script; POST, the
-- script sent is checked or run (see 'Write.runMetaScript'), as the
-- "action" parameter tells ("apply" or "check"), and comes back with the
-- result, to correct it
serveMetadataEditor :: ActM ()
serveMetadataEditor = ifAdmin $ editorPage "" Nothing

serveMetaScript :: ActM ()
serveMetaScript = ifAdmin $ do
  script <- T.replace "\r\n" "\n" <$> formParam "script"
  action <- formParam "action"
  let check = action /= ("apply" :: T.Text)
  withEditRequest script $ do
    ss <- asksK id
    loginM <- asksK (K.login . K.requestState)
    result <- case MS.parseScript script of
      Left err -> return $ Left (T.pack err)
      Right [] -> return $ Left "the script has no command"
      Right cmds -> do
        r <- liftIO $ Write.runMetaScript ss loginM Nothing check cmds
        return $ either (Left . Edit.saveFailureText) (Right . Write.metaScriptResult check) r
    editorPage script (Just result)

-- | The page of the metadata editor, with its script and result
editorPage :: T.Text -> Maybe (Either T.Text [T.Text]) -> ActM ()
editorPage script result = do
  let guide = snd <$> embeddedDoc "metadata-script.md" False
                                  (TE.decodeUtf8Lenient DP.metadataScriptPage)
  html =<< V.renderMetadataEditor script result guide

-- | The metadata page (see 'serveMetadata')
metadataPage :: K.PagesDB -> ActM TL.Text
metadataPage db = do
  ctx <- asksK (K.context . K.requestState)
  admin <- Auth.isAdmin
  let idx = K.pagesIndex db
      sources = sortOn textOrder [ s | K.KeyText s <- RDI.getFieldKeys idx K.FieldSource ]
      -- the tags, the fields of kiwi, then the custom fields by name
      fields = [K.FieldTag, K.FieldLang] ++ [K.FieldAccess | admin]
               ++ map K.FieldCustom (sortOn (\n -> (textOrder n, n)) $
                                     map K.cmcName $ K.customMetaConfig db)
      section s =
        let sub = RDI.narrow idx (U.qOnly K.FieldSource s)
        in (s, [ (f, fieldLink s f, description f, map (fmap $ entry s sub f) $ keysForest f keys)
               | f <- fields, let keys = RDI.getFieldKeys sub f, not (null keys) ])
      -- a custom field: the pages of the source having it
      fieldLink s f@(K.FieldCustom _) =
        Just $ Browse.browseUrl ctx $ Browse.addFieldToReq (Browse.sourcesReq $ S.singleton s) f
      fieldLink _ _ = Nothing
      -- a custom field: its description, else its name
      description (K.FieldCustom n) =
        Just $ case [ d | c <- K.customMetaConfig db, K.cmcName c == n, Just d <- [K.cmcDescription c] ] of
          d : _ -> d
          [] -> n
      description _ = Nothing
      entry s sub f k = V.MetaEntry
        { V.metaLabel = keyLabel f k
        , V.metaCopy  = keyCopy f k
        , V.metaLink  = Browse.browseUrl ctx $ Browse.addToReq (Browse.sourcesReq $ S.singleton s) (f, k)
        , V.metaCount = S.size $ RDI.lookupIndex sub f k }
  V.renderMetadata admin (map section sources)
  where
    -- a sub-tag shows its last segment, below its parent
    keyLabel K.FieldTag (K.KeyText t) = case reverse (Tags.tagToSegments t) of
      seg : _ -> seg
      []      -> t
    keyLabel _ k = Browse.showKeyLabel k
    keyCopy K.FieldTag (K.KeyText t) = Tags.prettyTag t
    keyCopy _ k = Browse.showKeyLabel k
    -- texts without case nor accents, tags segment by segment (the raw
    -- segment breaks ties, so that a tag is followed by its sub-tags), the
    -- other keys (numbers, dates...) in their natural order
    keysForest K.FieldTag keys = tagsForest $ sortOn (map segOrder . fst)
      [ (Tags.tagToSegments t, k) | k@(K.KeyText t) <- keys ]
    keysForest _ keys = [ Tree.Node k [] | k <- sortOn keyOrder keys ]

-- | Order of a segment of a tag: without case nor accents, the raw segment
-- breaking ties, so that a tag is followed by its sub-tags
segOrder :: T.Text -> (T.Text, T.Text)
segOrder seg = (textOrder seg, seg)

-- | Order of the texts (sources, metadata keys), without case nor accents,
-- the ligatures written as their letters ("œufs" as "oeufs")
textOrder :: T.Text -> T.Text
textOrder = T.replace "æ" "ae" . T.replace "œ" "oe" . stripAccents . T.toLower

-- | Order of the keys of a field: the texts without case nor accents (the raw
-- text breaks ties), the other keys (numbers, dates...) in their natural
-- order
keyOrder :: K.DocIndexKey -> Either (T.Text, T.Text) K.DocIndexKey
keyOrder (K.KeyText t) = Left (textOrder t, t)
keyOrder k = Right k

-- | Tags sorted segment by segment, as a forest of tags and sub-tags. The
-- parents are among the tags, since 'K.FieldTag' has every tag prefix.
tagsForest :: [(K.TagSegments, a)] -> Tree.Forest a
tagsForest [] = []
tagsForest ((segs, x) : rest) = Tree.Node x (tagsForest children) : tagsForest others
  where (children, others) = span ((segs `isPrefixOf`) . fst) rest


-- | Number of pages listed on the browse page without intersection
recentPagesCount :: Int
recentPagesCount = 20

-- | Browse page: the pages matching the request, links to toggle the keys of
-- union fields (sources), and links to narrow the request with intersection
-- fields (next tags, custom fields keys) or to remove one of their keys.
-- Without intersection in the request (none at all, or only sources), only
-- the most recently modified pages are listed. A link switches between the
-- archives and the other pages, when the user can read archives.
serveBrowseAll :: [(T.Text, T.Text)] -> ActM ()
serveBrowseAll params = do
  db <- getRestrictedDB
  ctx <- asksK (K.context . K.requestState)
  admin <- Auth.isAdmin
  archives <- hasArchives
  -- the sources and the archive mode are those of the context
  case Browse.decodeReq (K.customMetaConfig db) (Url.withoutContextParams params) of
    Left err -> serveBadRequest err
    -- the access groups of the pages are only known by admins
    Right req | not admin && M.member K.FieldAccess req ->
                  serveBadRequest "unknown parameter: access"
    Right req ->
      let req' = Browse.sourcesReq (K.contextSources ctx) <> req
          switchCtx = ctx { K.contextArchive = not $ K.contextArchive ctx }
          switch = if archives || K.contextArchive ctx
                   then Just $ Browse.browseUrl switchCtx req' else Nothing
          ba = metaIndex db ctx req'
      in V.renderBrowseAll (baToggles ba) switch (baNextStep ba) (baActive ba)
                           (baListing ba) (baPages ba) >>= htmlETag db

-- | Contents of the browse page (see 'serveBrowseAll'), except the link to
-- switch between the archives and the other pages
data BrowseAll = BrowseAll
  { baToggles  :: [(K.MetaField, [V.Toggle])]          -- ^ keys of union fields
  , baNextStep :: V.BrowseMenu     -- ^ links narrowing the request
  , baActive   :: V.BrowseFilters  -- ^ keys of the request, with links removing them
  , baListing  :: V.PagesListing
  , baPages    :: [K.Page]
  }

-- | Contents of the browse page of a request, from the pages the user can
-- read, with links in the navigation context
metaIndex :: K.PagesDB -> K.Context -> Browse.BrowseAllReq -> BrowseAll
metaIndex db ctx req =
  let idx = K.pagesIndex db
      subset = if M.null req then idx
               else RDI.narrow idx $ Browse.reqToQuery req
      reqKeySet f = M.findWithDefault S.empty f req
      reqKeys = S.toList . reqKeySet
      isUnion f = case Browse.fieldCombination f of
        Browse.Union        -> True
        Browse.Intersection -> False
      -- keys of a field that can be in the request: those of the selected
      -- pages narrow it, while alternatives to an union are those of the
      -- pages matching the other fields of the request, with the selected
      -- ones, so that they can be removed (a source without pages with the
      -- tags of the request, or in the archives)
      fieldKeys K.FieldSource = S.toList $ otherSources <> reqKeySet K.FieldSource
      fieldKeys f = if isUnion f
                    then S.toList $ S.fromList (RDI.getFieldKeys idx f) <> reqKeySet f
                    else RDI.getFieldKeys subset f
      -- sources of the pages matching the other fields of the request,
      -- without narrowing the index again: from the ids (source, page id)
      otherSources
        | M.null others = S.fromList $ RDI.getFieldKeys idx K.FieldSource
        | not (M.member K.FieldSource req) =
            S.fromList $ RDI.getFieldKeys subset K.FieldSource
        | otherwise = S.map (K.KeyText . fst) $ RDI.queryIdSet idx $
                      Browse.reqToQuery others
        where others = M.delete K.FieldSource req
      -- tags specific handling
      allTagsSegs = Tags.tagsListSubSegments $ K.fromKeys $ fieldKeys K.FieldTag
      queryTagsSegs = Tags.tagsListSubSegments $ K.fromKeys $ reqKeys K.FieldTag
      nextTags = Tags.filterRootTags $ fastListDiff allTagsSegs queryTagsSegs
      tags = (K.FieldTag, map (K.KeyText . Tags.segmentsToTag) nextTags)
      -- sources and custom fields
      fields = K.FieldSource : relevantFields subset (K.customMetaConfig db)
      -- union fields: each key is a toggle, adding or removing it
      toggles = [ (f, map (toggle f) $ sortOn keyOrder $ fieldKeys f)
                | f <- fields, isUnion f ]
      toggle f k
        | S.member k (reqKeySet f) =
            V.Toggle (keyLabel f k) (Browse.browseUrl ctx $ Browse.removeFromReq req (f,k)) True
        | otherwise =
            V.Toggle (keyLabel f k) (Browse.browseUrl ctx $ Browse.addToReq req (f,k)) False
      -- intersection fields: the keys narrowing the request, and the keys
      -- of the request with a link to remove them
      menu = tags : filterOut [ (f, sortOn keyOrder $ fieldKeys f)
                              | f <- fields, not (isUnion f) ]
      nextStep = [ (f, fieldLink f, byLabel f $ map (nextStepLink f) keys) | (f, keys) <- menu ]
      -- a custom field selects the pages having it, unless it is in the
      -- request
      fieldLink f@(K.FieldCustom _)
        | not (M.member f req) = Just $ Browse.browseUrl ctx $ Browse.addFieldToReq req f
      fieldLink _ = Nothing
      -- the next tags are sorted as displayed, without case nor accents: the
      -- sub-tags of the tags of the request ("> ski") come first
      byLabel K.FieldTag = sortOn (\(label, _) -> (textOrder label, label))
      byLabel _ = id
      -- keys already in the request are not proposed again
      filterOut = mapMaybe $ \(f, ks) ->
        case filter (`S.notMember` reqKeySet f) ks of
          [] -> Nothing
          a  -> Just (f, a)
      -- a field without keys: the pages having it
      active = concat
        [ if S.null ks then [(f, Nothing, Browse.browseUrl ctx $ M.delete f req)]
          else [ (f, Just $ keyLabel f k, Browse.browseUrl ctx $ Browse.removeFromReq req (f,k))
               | k <- S.toList ks ]
        | (f, ks) <- M.toList req, not (isUnion f) ]
      -- produce a label and a link to a narrower request
      nextStepLink f k = (nextStepLabel f k, Browse.browseUrl ctx $ Browse.addToReq req (f,k))
      -- most recently modified first, only the latest ones without
      -- intersection
      byMTime = sortOn (Down . K.pageMTime) $ RDI.documentsList subset
      listing = if all isUnion (M.keys req) then V.RecentPages else V.AllPages
      pages = case listing of
        V.RecentPages -> take recentPagesCount byMTime
        V.AllPages    -> byMTime
  in BrowseAll toggles nextStep active listing pages
  where
    nextStepLabel K.FieldTag (K.KeyText tag) = case Tags.tagToSegments tag of
      (t:[]) -> t
      segs      -> T.concat ["> ", last segs]
    nextStepLabel f k = keyLabel f k

    keyLabel K.FieldTag (K.KeyText tag) = Tags.prettyTag tag
    keyLabel _ k = Browse.showKeyLabel k

    relevantFields idx cmcs =
      let cardinal = RDI.cardinal idx
          relevants = filter (ratioReached cardinal) cmcs
      in fmap (K.FieldCustom . K.cmcName) relevants
      where
        ratioReached total cmc
          | K.cmcThreshold cmc > 1  = False -- never reached
          | K.cmcThreshold cmc <= 0 = True  -- always reached
          | otherwise =
              let fieldCardinal = S.size $ RDI.queryIdSet idx $
                                  U.qHasField (K.FieldCustom $ K.cmcName cmc)
                  ratio = fromIntegral fieldCardinal / fromIntegral total
              in ratio >= K.cmcThreshold cmc


-- | Full text search, in the pages of the navigation context. The query is
-- stemmed in the lang of the sources of the context (see 'searchLang'), unless
-- it starts with a lang code ("fr:")
serveSearch :: T.Text -> ActM ()
serveSearch query
  | Just uid <- T.strip <$> T.stripPrefix "uid:" (T.stripStart query), not (T.null uid) =
      serveUidSearch query uid
  | otherwise = do
    db <- getRestrictedDB
    allDB <- getDB
    ctx <- asksK (K.context . K.requestState)
    let sources = K.contextSources ctx
        -- all the sources, as those the context can have (see 'withContext')
        allSources = [ s | K.KeyText s <- RDI.getFieldKeys (K.pagesIndex allDB) K.FieldSource ]
        ctxLang = searchLang (fromMaybe K.defaultLangSetting $ K.metaLang $ K.defaultMeta allDB)
                             (K.sourcesConfig allDB)
                             allSources sources
        -- the lang prefix of the query, if any, is displayed with the query
        lang = fst $ queryLang ctxLang query
        -- in the restricted index, and in the sources context
        visible uid = isJust (findPage db uid) &&
                      (S.null sources || S.member (fst uid) sources)
        terms = queryTerms ctxLang query
        (found, more) = searchPages (K.searchEngine db) visible terms
        -- each page with the query terms found in its content
        pages = [ (p, ts) | (uid, ts) <- found, Just p <- [findPage db uid] ]
      in case pages of
           -- un seul résultat, on y va
           [(p, _)] -> redirect $ TL.fromStrict $ Url.inContext ctx $ Url.pageUrl p
           _        -> do r <- V.renderSearchResults lang query
                                 [ (p, excerpt ts p) | (p, ts) <- pages ] more
                          htmlETag db r


-- | Search of a uid ("uid:UID"), in the sources of the context: the pages
-- with this uid, the file with this uid (when a page readable by the user
-- links it, as for 'serveFile'), and the pages linking this uid, as a page
-- ("page:") or as a file ("file:"), in the archive mode of the context
serveUidSearch :: T.Text -> T.Text -> ActM ()
serveUidSearch query uid = do
  db <- getRestrictedDB
  allDB <- getDB
  loginM <- asksK (K.login . K.requestState)
  ctxSources <- asksK (K.contextSources . K.context . K.requestState)
  let sources = [ s | K.KeyText s <- RDI.getFieldKeys (K.pagesIndex allDB) K.FieldSource
                    , S.null ctxSources || S.member s ctxSources ]
      pages = mapMaybe (\s -> findPage db (s, uid)) sources
      files = [ (s, servedName $ FP.takeFileName path)
              | s <- sources, Just path <- [M.lookup (s, uid) (K.sourceFiles allDB)]
              , not $ null $ RDI.query (K.pagesIndex allDB) $
                  DI.And [U.qOnly K.FieldFile (s, uid), Auth.readableAnyArchiveQuery loginM] ]
      linking = sortOn (textOrder . K.pageTitle) $ RDI.query (K.pagesIndex db) $
                  DI.Or [ U.qOnly f (s, uid) | s <- sources, f <- [K.FieldLink, K.FieldFile] ]
  r <- V.renderUidSearch query uid pages files linking
  htmlETag db r


-- | Runs the editor of the config (command and arguments) on the file of the
-- page. Without editor, the route answers 404 (see 'Kiwi.Server').
serveEditPage :: (FP.FilePath, [String]) -> K.PageUID -> ActM ()
serveEditPage (cmd, args) pgId = do
  db <- getDB
  case findPage db pgId of
    Nothing -> serveNotFound
    Just p -> do
      logger <- asksK K.logger
      let editorFailed msg = logger L.Warn $ T.pack $ "editor failed: " ++ msg
      -- the editor may outlive the request: wait for it in a thread,
      -- so that it does not stay a zombie, and log its failures
      _ <- liftIO $ forkIO $ do
        r <- try $ Proc.spawnProcess cmd (args ++ [K.pageAbsoluteFSPath p]) >>= Proc.waitForProcess
        case r of
          Left e -> editorFailed $ show (e :: IOException)
          Right (ExitFailure c) -> editorFailed $ cmd ++ " : exit code " ++ show c
          Right ExitSuccess -> pure ()
      html "ok"
      

-- | Right of the user of the request on the page, if any
accessLevel :: K.Page -> ActM (Maybe K.AccessLevel)
accessLevel p = do
  db <- getDB
  (\loginM -> Auth.pageAccessLevel db loginM p) <$> asksK (K.login . K.requestState)

-- | Runs the action on the page and the right of the user, when the user can
-- edit it (write right). A page that the user can not read is not found,
-- as on its view (the archive mode does not matter).
withEditablePage :: K.PageUID -> (K.Page -> K.AccessLevel -> ActM ()) -> ActM ()
withEditablePage uid run = do
  pM <- findFreshPage uid
  case pM of
    Nothing -> serveNotFound
    Just p -> do
      levelM <- accessLevel p
      case levelM of
        Nothing -> serveNotFound
        Just level | level >= K.AccessWrite -> run p level
                   | otherwise -> serveForbidden

-- | Editor of a page, for a user with the write right, at the given line of
-- its body, if any: its header (see 'Kiwi.Edit.editorMeta') and its body,
-- read from the file, each one with its hash, to detect a change of the
-- file at its save.
serveEditor :: K.PageUID -> Maybe Int -> ActM ()
serveEditor uid lineM = withEditablePage uid $ \p level -> do
  cmc <- K.customMetaConfig <$> getDB
  fileE <- liftIO $ Write.readPageFile (K.pageAbsoluteFSPath p)
  case fileE >>= \(_, t) -> (,) (Edit.splitFile t) <$> Edit.editorMeta cmc level t of
    Left e -> serveFailure $ T.pack e
    Right ((rawHeader, body), meta) -> do
      vocabulary <- metaVocabulary (fst $ K.pageUID p) (level >= K.AccessAdmin)
      db <- getDB
      -- the files that the page links, by name
      let source = fst (K.pageUID p)
          files = sortOn (textOrder . T.pack . servedName . FP.takeFileName . snd)
                    [ (u, path) | u <- U.nodup (K.pageFiles p)
                                , Just path <- [M.lookup (source, u) (K.sourceFiles db)] ]
      r <- V.renderEditor p (level >= K.AccessAdmin) (meta, Edit.textHash rawHeader)
                          (body, Edit.textHash body) (fromMaybe 1 lineM) vocabulary files
      -- the text of the file is not kept by the browser
      setHeader "Cache-Control" "no-store"
      html r

-- | What the editor of a header proposes in this source (see
-- 'V.VocabularyEntry'): the keys that a header can have, and the values of
-- the pages of the source that the user can read, archives included, each
-- list in the order of the metadata page; the access with the admin right
-- only (see 'Edit.editorMeta'), never the keys of kiwi ('Meta.kiwiKeys').
metaVocabulary :: T.Text -> Bool -> ActM [V.VocabularyEntry]
metaVocabulary source admin = do
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  let idx = RDI.narrow (K.pagesIndex db) $
              DI.And [U.qOnly K.FieldSource source, Auth.readableAnyArchiveQuery loginM]
      values f = map Browse.showKeyLabel $ sortOn keyOrder $ RDI.getFieldKeys idx f
      tags = map Tags.prettyTag $ sortOn (map segOrder . Tags.tagToSegments)
               [ t | K.KeyText t <- RDI.getFieldKeys idx K.FieldTag ]
      langs = sortOn textOrder $ "auto" : concat [ [n, "auto/" <> n]
                                                 | l <- [minBound .. maxBound], let n = K.langName l ]
      entry k vs = V.VocabularyEntry k vs [] Nothing
      custom c = (entry (K.cmcName c) $ case K.cmcType c of
                    K.CmtBool -> ["no", "yes"]
                    _ -> values (K.FieldCustom $ K.cmcName c))
                   { V.vocDescription = K.cmcDescription c }
  return $ sortOn (textOrder . V.vocKey) $
    [ entry "title" [], entry "summary" [], entry "tags" tags, entry "lang" langs
    , entry "archive" ["no", "yes"] ] ++
    [ (entry "access" (values K.FieldAccess)) { V.vocRights = ["r", "w", "a"] } | admin ] ++
    map custom (K.customMetaConfig db)

-- | Runs the action on the page when the user can delete it (admin right
-- on the page; see 'withEditablePage' for the other cases)
withDeletablePage :: K.PageUID -> (K.Page -> ActM ()) -> ActM ()
withDeletablePage uid run = withEditablePage uid $ \p level ->
  if level >= K.AccessAdmin then run p else serveForbidden

-- | Confirmation of the deletion of a page, for a user with the admin right
-- on it (see 'deleteForm')
serveDeletePage :: K.PageUID -> ActM ()
serveDeletePage uid = withDeletablePage uid $ \p -> do
  fileE <- liftIO $ Write.readPageFile (K.pageAbsoluteFSPath p)
  case fileE of
    Left e -> serveFailure $ T.pack e
    Right (bytes, _) -> do
      r <- deleteForm p (Edit.fileHash bytes) Nothing "" False >>= V.renderDeletePage
      setHeader "Cache-Control" "no-store"
      html r

-- | What the confirmation of the deletion of a page shows (see
-- 'V.DeleteForm'), from the hash of its file, the failure of the previous
-- request, the message and the box of the files sent: the pages linking to
-- it that the user can read (archives included), the files that only it
-- links (see 'Write.orphanFiles')
deleteForm :: K.Page -> T.Text -> Maybe T.Text -> T.Text -> Bool -> ActM V.DeleteForm
deleteForm p hash errorM message filesToo = do
  full <- getDB
  loginM <- asksK (K.login . K.requestState)
  admin <- Auth.isAdmin
  cd <- asksK K.contentDir
  let (source, _) = K.pageUID p
      top = cd FP.</> T.unpack source
      path = K.pageAbsoluteFSPath p
      backlinks = sortOn (textOrder . K.pageTitle) $ RDI.query (K.pagesIndex full) $
                    DI.And [ U.qOnly K.FieldLink (K.pageUID p), Auth.readableAnyArchiveQuery loginM ]
      orphans = Write.orphanFiles full p
      -- the paths for the admins only, the names of the files for the others
      fileName f = T.pack $ if admin then f else servedName (FP.takeFileName f)
      files = [ (u, fileName f) | (u, f) <- orphans ]
  return V.DeleteForm
    { V.dfPage = p
    , V.dfHash = hash
    , V.dfPath = if admin then Just (FP.makeRelative top path) else Nothing
    , V.dfBacklinks = filter ((/= K.pageUID p) . K.pageUID) backlinks
    , V.dfFiles = files
    , V.dfError = errorM
    , V.dfMessage = message
    , V.dfDeleteFiles = filesToo }

-- | Deletes a page (see 'Write.deletePage'), with the files that only it
-- links when asked (their uids as shown by the confirmation), and redirects
-- to the home page (303); on a failure, the confirmation is shown again,
-- with the reason (409 when the page or its files changed meanwhile)
serveDeleteRequest :: K.PageUID -> T.Text -> Maybe T.Text -> Bool -> [T.Text] -> ActM ()
serveDeleteRequest uid hash messageM filesToo fileUids = withDeletablePage uid $ \p ->
  withEditRequest "" $ do
    ss <- asksK id
    loginM <- asksK (K.login . K.requestState)
    result <- liftIO $ Write.deletePage ss loginM messageM uid hash (if filesToo then fileUids else [])
    case result of
      Right () -> do
        status Net.status303
        setHeader "Location" "/"
      Left f -> do
        loc <- V.getLocales
        let (code, reason) = case f of
              Edit.SaveConflict -> (Net.status409, K.loc_DeleteConflict loc)
              Edit.SaveNotApplied e -> (Net.status409, T.pack e)
              Edit.SaveInvalid e -> (Net.status400, T.pack e)
              Edit.SaveForbidden e -> (Net.status403, T.pack e)
              Edit.SaveFailed e -> (Net.status500, T.pack e)
        case f of
          Edit.SaveFailed e -> logMsg L.Error $ T.pack $ "deletion failed: " ++ e
          _ -> return ()
        -- the page as it is now, to confirm again
        db <- getDB
        let current = fromMaybe p (findPage db uid)
        fileE <- liftIO $ Write.readPageFile (K.pageAbsoluteFSPath current)
        let hash' = either (const hash) (Edit.fileHash . fst) fileE
        r <- deleteForm current hash' (Just reason) (fromMaybe "" messageM) filesToo >>= V.renderDeletePage
        status code
        html r

-- | Largest text of a page that can be saved or previewed, in characters
maxPageLength :: Int
maxPageLength = 1000000

-- | Runs the action when the request comes from a page of kiwi (see
-- 'sameOrigin') and its text is not too long, or answers 403 or 413
withEditRequest :: T.Text -> ActM () -> ActM ()
withEditRequest text run = do
  same <- sameOrigin
  if | not same -> do status Net.status403
                      Scotty.text "forbidden origin"
     | T.length text > maxPageLength -> do status Net.status413
                                           Scotty.text "the page is too long"
     | otherwise -> run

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

-- | Saves the header and the body of a page sent by its editor (see
-- 'Kiwi.Edit.editorChange'), when neither has changed since the edition
-- (same hashes), and when the page can be loaded (its uid is kept, see
-- 'Kiwi.Meta.kiwiKeys'), with git commits (see 'Write.updatePage'). The
-- answer is the URL of the page, with the keys that the user can not change
-- in the Kiwi-Ignored-Keys header, if any; 409 when the file changed, 400
-- when the text can not be saved. The message, if any, is added to the one
-- of the commit.
serveSavePage :: K.PageUID -> (T.Text, T.Text) -> (T.Text, T.Text) -> Maybe T.Text -> ActM ()
serveSavePage uid (meta, metaHash) (body, bodyHash) messageM =
  withEditablePage uid $ \p level -> withEditRequest (meta <> body) $ do
  ss <- asksK id
  user <- maybe "" K.loginUser <$> asksK (K.login . K.requestState)
  result <- liftIO $ Write.updatePage ss user messageM p
              (Edit.editorChange level metaHash bodyHash meta body)
  case result of
    Right (_, ignored) -> do
      unless (null ignored) $
        setHeader "Kiwi-Ignored-Keys" $ TL.fromStrict $ T.intercalate ", " ignored
      Scotty.text $ TL.fromStrict $ Url.pageUIDUrl uid
    Left f -> saveFailed f

-- | Answer of the browser editor to a failed save or creation: 403, 409
-- (the file changed), 400 (with the reason), 500
saveFailed :: Edit.SaveFailure -> ActM ()
saveFailed f = case f of
  Edit.SaveForbidden e -> do
    status Net.status403
    Scotty.text $ TL.pack e
  -- the browser editor sends the whole text: its change always applies
  Edit.SaveNotApplied e -> do
    status Net.status409
    Scotty.text $ TL.pack e
  Edit.SaveConflict -> do
    status Net.status409
    Scotty.text "the page has changed since its edition"
  Edit.SaveInvalid e -> do
    status Net.status400
    Scotty.text $ TL.pack e
  Edit.SaveFailed e -> serveFailure $ T.pack e

-- | Runs the action when the user of the request can create a page in this
-- source (see 'Write.canCreateIn'); 404 for an unknown source
withCreatableSource :: T.Text -> ActM () -> ActM ()
withCreatableSource source run = do
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  if | M.notMember source (K.dbSources db) -> serveNotFound
     | Write.canCreateIn db loginM source -> run
     | otherwise -> serveForbidden

-- | Runs the action with the folder (from the top of the source) where the
-- files sent by the editor of this page go, the one of its file, when the
-- user can edit it (see 'withEditablePage'); without page (the form of a
-- new page), INBOX (the folder of the page is chosen when it is saved, and
-- the files that it links follow it, see 'Write.createPage'), when the user
-- can create a page there (see 'withCreatableSource')
withFileFolder :: T.Text -> Maybe T.Text -> (FP.FilePath -> ActM ()) -> ActM ()
withFileFolder source pageM run = case pageM of
  Just pId -> withEditablePage (source, pId) $ \p _ -> do
    cd <- asksK K.contentDir
    run $ FP.takeDirectory $ FP.makeRelative (cd FP.</> T.unpack source) (K.pageAbsoluteFSPath p)
  Nothing -> withCreatableSource source $ run Write.inboxFolder

-- | Adds a file sent by the editor of a page (its uid; none for a new page)
-- to the folder of the page (see 'withFileFolder', 'Write.addFile'), under
-- this name with a new uid; its bytes are the body of the request, at most
-- 'K.maxUploadSize' (413 above). The answer is JSON: its uid, its name, and
-- the text that the editor inserts to link it ('V.insertFileLink'); 400 for
-- a name that kiwi does not serve (a page…, see 'Files.uploadName').
serveNewFile :: T.Text -> Maybe T.Text -> T.Text -> ActM ()
serveNewFile source pageM sentName = withFileFolder source pageM $ \dir -> withEditRequest "" $
  case Files.uploadName sentName of
    Nothing -> do
      status Net.status400
      Scotty.text "invalid file name"
    Just name -> do
      maxSize <- asksK K.maxUploadSize
      headers <- Wai.requestHeaders <$> request
      let declared = lookup Net.hContentLength headers >>= readMaybe . BC.unpack
          tooLarge = do status Net.status413
                        Scotty.text "the file is too large"
      if maybe False (> maxSize) declared then tooLarge else do
        next <- Scotty.bodyReader
        cd <- asksK K.contentDir
        let folder = cd FP.</> T.unpack source FP.</> dir
        -- INBOX may not exist yet
        liftIO $ D.createDirectoryIfMissing True folder
        tmpM <- liftIO $ Write.receiveFile folder maxSize next
        case tmpM of
          Nothing -> tooLarge
          Just tmp -> do
            ss <- asksK id
            user <- maybe "" K.loginUser <$> asksK (K.login . K.requestState)
            result <- liftIO $ Write.addFile ss user source dir name tmp
            case result of
              Right (uid, rel) -> Scotty.json $ A.object
                [ "uid" A..= uid
                , "name" A..= servedName (FP.takeFileName rel)
                , "link" A..= V.insertFileLink rel uid ]
              Left f -> saveFailed f

-- | Deletes a file that the editor of a page (its uid; none for a new page)
-- sent (see 'serveNewFile'), when no page links it (see 'Write.deleteFile';
-- 409 otherwise), with the right to send files from this editor
serveDeleteFile :: T.Text -> T.Text -> Maybe T.Text -> ActM ()
serveDeleteFile source uid pageM = withFileFolder source pageM $ \_ -> withEditRequest "" $ do
  ss <- asksK id
  user <- maybe "" K.loginUser <$> asksK (K.login . K.requestState)
  result <- liftIO $ Write.deleteFile ss user source uid
  either saveFailed (const $ Scotty.text "") result

-- | The sources where the user can create a page, each one a link to its
-- form (see 'serveNewPage'); 401 or 403 when there is none
serveNewPageSources :: ActM ()
serveNewPageSources = do
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  case Write.creatableSources db loginM of
    [] -> serveForbidden
    sources -> V.renderNewPageSources sources >>= html

-- | Form of a new page in this source, for a user who can create a page
-- there: the editor of a page, with a header holding an empty title, and an
-- empty body
serveNewPage :: T.Text -> ActM ()
serveNewPage source = withCreatableSource source $ do
  admin <- Auth.isAdmin
  vocabulary <- metaVocabulary source admin
  db <- getDB
  cd <- asksK K.contentDir
  let auto = maybe True K.scAutoLocation $ find ((== source) . K.scSourceName) (K.sourcesConfig db)
      folders = sortOn textOrder $ map T.pack $ Write.sourceFolders cd db source
      place = if admin then Just (V.NewPlace folders auto) else Nothing
  r <- V.renderNewPage source place "title: " vocabulary
  setHeader "Cache-Control" "no-store"
  html r

-- | Creates a page in this source from the header and the body sent by the
-- form of a new page (see 'Write.createPage'), with the message of the
-- commit, if any: for an admin, in the folder given (INBOX when empty) and
-- under the name given (the title when empty); for another account, in the
-- folder that kiwi chooses (a folder or a name given is refused). The
-- header must have a title. The answer is the URL of the new page; 400 when
-- the text can not be saved.
serveCreatePage :: T.Text -> Maybe FP.FilePath -> Maybe FP.FilePath -> Maybe T.Text -> T.Text -> T.Text
                -> ActM ()
serveCreatePage source folderM nameM messageM meta body =
  withCreatableSource source $ withEditRequest (meta <> body) $ do
  cmc <- K.customMetaConfig <$> getDB
  case Edit.metaText meta >>= \m -> (,) m <$> parseHeader cmc m of
    Left e -> do
      status Net.status400
      Scotty.text $ TL.pack e
    Right (_, header) | maybe True (T.null . T.strip) (K.metaTitle header) -> do
      status Net.status400
      Scotty.text "a new page needs a title"
    Right (meta', _) -> do
      ss <- asksK id
      loginM <- asksK (K.login . K.requestState)
      admin <- Auth.isAdmin
      let placement = if admin || isJust folderM || isJust nameM
                        then Write.AdminPlaced folderM nameM else Write.KiwiPlaced
      result <- liftIO $ Write.createPage ss loginM messageM source placement (Edit.joinFile meta' body)
      case result of
        Right (uid, _) -> Scotty.text $ TL.fromStrict $ Url.pageUIDUrl uid
        Left f -> saveFailed f

-- | The folder where kiwi would file a new page of this source, from the
-- header and the body sent by its form (the Auto button of an admin, see
-- 'Write.suggestFolder'); 400 with the reason when they are not a page
serveSuggestPath :: T.Text -> T.Text -> T.Text -> ActM ()
serveSuggestPath source meta body =
  withCreatableSource source $ withEditRequest (meta <> body) $ do
  admin <- Auth.isAdmin
  if not admin then serveForbidden else do
    ss <- asksK id
    folderE <- case Edit.metaText meta of
      Left e -> return (Left e)
      Right meta' -> liftIO $ Write.suggestFolder ss source (Edit.joinFile meta' body)
    case folderE of
      Left e -> do
        status Net.status400
        Scotty.text $ TL.pack e
      Right folder -> Scotty.text $ TL.pack folder

-- | Preview of a body sent by the editor of a page, as the body of the page
-- (its links in its source), or by the form of a new page of a source
-- (empty id): an HTML fragment, or 400 with the reason when it can not be
-- read
servePreview :: K.PageUID -> T.Text -> ActM ()
servePreview (source, pId) sent
  | T.null pId = withCreatableSource source $ withEditRequest sent $
      preview (\db content -> newPageDoc (K.sourceFiles db) source content)
  | otherwise = withEditablePage (source, pId) $ \p _ -> withEditRequest sent $
      preview (\db content -> pageDoc (K.sourceFiles db) p { K.pageBody = content })
  where
    preview toDoc = do
      db <- getRestrictedDB
      case toDoc db sent of
        Left e -> do
          status Net.status400
          Scotty.text $ TL.pack e
        Right doc -> html $ V.renderPreview (fmap K.pageSummary . findPage db) doc

serveLogin :: ActM ()
serveLogin = do
  r <- V.renderLoginForm False
  html r

-- | On failure, the login form is displayed again with an error message
logUserIn :: ActM ()
logUserIn = do
  name <- formParam "username"
  pass <- formParam "password"
  addr <- Auth.clientAddress . show . Wai.remoteHost <$> request
  -- the accounts file is read again: a new account can log in at once
  Auth.reloadAccounts
  accounts <- liftIO . readIORef =<< asksK K.accounts
  sem <- asksK K.loginSem
  accountM <- liftIO $ Auth.checkLogin sem accounts name pass
  case accountM of
    Nothing -> do
      logMsg L.Warn $ "login failed from " <> addr <> ": " <> Auth.sanitizeLogText name
      r <- V.renderLoginForm True
      status Net.status401
      html r
    Just account -> do
      let user = K.accountId account
      token <- liftIO Auth.newSessionToken
      now <- liftIO $ Time.getCurrentTime
      Auth.modifySessions $ M.insert (Auth.hashToken token) (Auth.newSession account now)
      Auth.setKiwiCookie token
      logMsg L.Info $ "login from " <> addr <> ": " <> user
      redirect "/"


logUserOut :: ActM ()
logUserOut = do
  Auth.deleteKiwiCookie
  authM <- Auth.getKiwiCookie
  case authM of
    Nothing -> redirect "/"
    Just token -> do
      let key = Auth.hashToken token
      sessions <- Auth.getSessions
      Auth.modifySessions $ M.delete key
      forM_ (M.lookup key sessions) $ \s -> logMsg L.Info $ "logout: " <> K.sessionUser s
      redirect "/"


logMsg :: L.LogLevel -> T.Text -> ActM ()
logMsg level msg = do
  logger <- asksK K.logger
  liftIO $ logger level msg


-- | A file of a source that is not a page, by its uid (see "Kiwi.Files"):
-- only when a page that the user can read links it (archives included), 404
-- when no page links it, 401 or 403 otherwise (see 'serveForbidden'). Its
-- type is given by its extension, and its name without its uid
-- (Content-Disposition). Browsers check its ETag (size and modification
-- time) at each use.
serveFile :: T.Text -> T.Text -> ActM ()
serveFile source uid = do
  let key = (source, uid)
      linked q = RDI.query (K.pagesIndex q) . DI.And . (U.qOnly K.FieldFile key :)
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  case M.lookup key (K.sourceFiles db) of
    Nothing -> serveNotFound
    Just relPath
      | null (linked db []) -> serveNotFound
      | null (linked db [Auth.readableAnyArchiveQuery loginM]) -> serveForbidden
      | otherwise -> do
          cd <- asksK K.contentDir
          let path = FP.joinPath [cd, T.unpack source, relPath]
              name = servedName $ FP.takeFileName relPath
          -- symbolic links followed
          infoE <- liftIO $ try $ do
            isFile <- D.doesFileExist path
            if isFile then Just <$> ((,) <$> D.getFileSize path <*> D.getModificationTime path)
            else return Nothing
          case infoE of
            Right (Just (size, mtime)) -> do
              let etag = T.concat [ "\"", T.pack (show size), "-"
                                  , T.pack (show (Time.diffUTCTime mtime epoch)), "\"" ]
              sent <- lookup Net.hIfNoneMatch . Wai.requestHeaders <$> request
              setHeader "ETag" $ TL.fromStrict etag
              setHeader "Cache-Control" "private, no-cache"
              unless (contentType (T.pack name) == "application/pdf") $
                setHeader "Content-Security-Policy" fileCSP
              if sent == Just (TE.encodeUtf8 etag) then status Net.status304 else do
                setHeader "Content-Type" $ TL.fromStrict $ contentType $ T.pack name
                setHeader "Content-Disposition" $ TL.fromStrict $ disposition $ T.pack name
                Scotty.file path
            Right Nothing -> serveNotFound
            Left (_ :: IOException) -> serveNotFound
  where
    epoch = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
    -- a file opened alone (an HTML document, an SVG image…) runs no script,
    -- in an origin of its own: it can not act in kiwi with the session of
    -- its reader, whoever put it in the source. It adds to the policy of
    -- 'Kiwi.Server.securityHeaders'. Not for the PDF files, that the
    -- browsers do not show in a sandbox, and whose viewers run no script of
    -- the origin of kiwi.
    fileCSP = "sandbox; default-src 'none'; img-src 'self'; style-src 'unsafe-inline'"
    -- by the extension of the name; the texts are in UTF-8, as the pages
    contentType name =
      let t = TE.decodeUtf8 $ defaultMimeLookup name
      in if "text/" `T.isPrefixOf` t && not ("charset" `T.isInfixOf` t)
         then t <> "; charset=utf-8" else t
    -- the name in ASCII for the old browsers, and in UTF-8 (RFC 6266)
    disposition name =
      let ascii = T.map (\c -> if c < ' ' || c > '~' || c == '"' || c == '\\' then '_' else c) name
      in T.concat [ "inline; filename=\"", ascii, "\"; filename*=UTF-8''"
                  , Url.urlEncodeText name ]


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
  _ -> serveFailure $ T.pack $ show e
  where missing k = serveBadRequest $ "missing parameter: " <> k

-- | An error of the server (500): it is logged, and not detailed on the page
serveFailure :: T.Text -> ActM ()
serveFailure e = do
  logMsg L.Error $ "request failed: " <> Auth.sanitizeLogText e
  r <- V.renderServerError
  status Net.status500
  html r


-- | 403 for a logged in user without the right, 401 for an anonymous one,
-- who may have it once logged in
serveForbidden :: ActM ()
serveForbidden = do
  loginM <- asksK (K.login . K.requestState)
  r <- V.renderForbidden
  status $ if isJust loginM then Net.status403 else Net.status401
  html r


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
      ss <- asksK id
      liftIO $ Write.freshPage ss p


-- | Set login from session cookie, if the session exists, has not expired,
-- and its account still exists (with the current groups of the account)
withLogin :: ActM a -> ActM a
withLogin run = do
  login' <- Auth.requestLogin
  local (setLogin login') run
  where
    setLogin l ss = ss { K.requestState = (K.requestState ss) { K.login = l } }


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


-- | Maximum number of ETags kept: beyond it, they are all forgotten
maxETags :: Int
maxETags = 10000

-- | Key of the ETag of the request: its reader, and its URL
etagKey :: ActM (Maybe (T.Text, [T.Text]), BS.ByteString)
etagKey = do
  req <- request
  loginM <- asksK (K.login . K.requestState)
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
  let etag = BS.concat [ "W/\"", TE.encodeUtf8 $ T.pack $ show $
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


ifAdmin :: ActM () -> ActM ()
ifAdmin a = withLogin $ do
  adm <- Auth.isAdmin
  if adm then a
    else serveForbidden


-- | The pages related to a page (see "Kiwi.Related"), among the pages of the
-- index (restricted, see 'getRestrictedDB') in the sources of the context,
-- the given ones left out
relatedOf :: K.PagesDB -> ActM (S.Set K.PageUID -> K.Page -> [K.Page])
relatedOf db = do
  ctxSources <- asksK (K.contextSources . K.context . K.requestState)
  let kept excluded uid = not (S.member uid excluded)
                          && (S.null ctxSources || S.member (fst uid) ctxSources)
  return $ \excluded -> Related.relatedPages (K.customMetaConfig db) (K.pagesIndex db) (kept excluded)

-- | The pages the user can read, archived or not according to the context
getRestrictedDB :: ActM K.PagesDB
getRestrictedDB = do
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  archive <- asksK (K.contextArchive . K.context . K.requestState)
  return db { K.pagesIndex = RDI.narrow (K.pagesIndex db) (Auth.readableQuery loginM archive) }

-- | Whether the user can read archived pages
hasArchives :: ActM Bool
hasArchives = do
  db <- getDB
  loginM <- asksK (K.login . K.requestState)
  return $ not $ S.null $ RDI.queryIdSet (K.pagesIndex db) (Auth.readableQuery loginM True)

