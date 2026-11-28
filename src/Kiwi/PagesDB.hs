module Kiwi.PagesDB
  ( updatePagesDB
  , reloadPages
  , pagesCount
  , warmUpSearchEngine
  , emptyPagesDB
  , brokenLinks
  , setKeywords      -- exported for tests
  ) where

import           Control.Concurrent (forkIO, getNumCapabilities)
import           Control.Concurrent.Async (mapConcurrently)
import           Control.Exception (IOException, evaluate, try)
import           Control.Monad (filterM, forM, forM_, unless, void, when)
import           Data.Bifunctor (first)
import           Data.IORef (atomicWriteIORef, readIORef)
import           Data.List (find, partition, sortOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (fromMaybe, isNothing)
import           Data.SearchEngine (insertDocs, deleteDoc)
import qualified Data.SearchEngine as SE
import qualified Data.Set as S
import qualified Data.Text as T
import qualified System.Directory as D
import qualified System.FilePath as FP
import           Text.Printf (printf)

import           Kiwi.Edit (writePageFile)
import qualified Kiwi.Files as Files
import qualified Kiwi.Git as Git
import           Kiwi.Keywords (emptyKeywords, updateKeywords)
import           Kiwi.Related (withKeywords)
import qualified Kiwi.Log as L
import           Kiwi.Meta (freshUid, isValidUid, writePage)
import           Kiwi.Search
import           Kiwi.Types
import           Kiwi.Pandoc (Loaded (..), loadPageIO)
import           Kiwi.Tags (tagSubSegments, segmentsToTag)
import           Kiwi.Utils (traverseDir, nubSort, isDotFile, isValidMdFilename, timeIO, tshow, countText,
                             sourceDir, sourceOfPath, groupMap)
import qualified Utils.DocIndex as DI
import qualified Utils.DocIndex.Restricted as RDI

-- | Reloads the pages of the kiwi (see 'updatePagesDB'). The caller holds
-- 'pagesDBLock', so that two reloads (or a reload and a page save) can not
-- overwrite each other; readers are never blocked.
reloadPages :: ServerState -> IO ()
reloadPages ss = do
  db' <- readIORef (pagesDB ss)
  (db, t) <- timeIO $ updatePagesDB (logger ss) (contentDir ss) db'
  atomicWriteIORef (pagesDB ss) db
  warmUpSearchEngine (searchEngine db)
  logger ss L.Info $ T.pack $ concat [ "pages reloaded in ", printf "%.2f" t
                                     , "s, ", pagesCount db, " pages" ]

pagesCount :: PagesDB -> String
pagesCount = show . RDI.cardinal . pagesIndex

-- | Evaluate the search engine in a thread, so that the first search after
-- a load does not wait for it
warmUpSearchEngine :: PageSearchEngine -> IO ()
warmUpSearchEngine se = void $ forkIO $ void $ evaluate $ SE.invariant se


-- | Loads the files of the pages that are new or modified since they were
-- loaded, and removes the pages of the files that are gone, or reloaded. A
-- file is reloaded when its modification time differs from the one of its
-- loaded page, so that renamed files, and files with an old date (copied,
-- synchronized), are loaded. The
-- index and the search engine get the same removals and insertions.
--
-- Each source gets its mode (see 'SourceMode'): read-only when its config
-- says so, or when its folder is not the top of a git repository (logged).
-- Kiwi writes no file of a read-only source.
--
-- Each page gets a uid unique in its source (see 'resolveUids'): in a source
-- where kiwi writes, the files whose uid changes are written and committed
-- (see 'writePageFiles'), and a page whose file can not be written is not
-- loaded; in a read-only source, a page without a valid uid, or whose uid
-- is used, is left out.
--
-- The other files of the sources get a uid (see 'resolveFiles'), and are
-- listed in 'sourceFiles'.
--
-- The links to missing pages are not logged: the /doctor page lists them
-- (an issue of the content, not of the server).
updatePagesDB :: L.Logger -> FP.FilePath -> PagesDB -> IO PagesDB
updatePagesDB logger' contentDir' db = do
    sources <- filter (not . isDotFile) <$> D.listDirectory contentDir'
    -- the pages are anywhere in the folder of their source, except in the
    -- hidden folders (".git"…) and those starting with '_'
    sourceDirs <- filterM D.doesDirectoryExist $ map (FP.combine contentDir') sources
    modes <- sourceModes logger' (sourcesConfig db) sourceDirs
    let writable source = M.lookup source modes == Just WriteAllowed
    (fsPaths, servable, ignored) <- sortPaths contentDir' . concat <$>
                                      mapM (\d -> traverseDir d readName) sourceDirs
    forM_ ignored $ \(p, why) -> logger' L.Debug $ T.pack $ concat [ "file ignored, ", p, ": ", why ]
    (files, fileErrors) <- resolveFiles logger' writable contentDir' (sourceFiles db) servable
    fsPathsAndMTime <- mapM addMTime fsPaths
    let toReload = [ p | (p, mt) <- fsPathsAndMTime, isModified p mt ]
        keptPaths = S.difference (S.fromList fsPaths) (S.fromList toReload)
        -- the pages of the files that are gone, or reloaded: a reloaded file
        -- may give another page id, or no page if it can not be loaded
        removedPages = [ pg | pg <- dbPages, not $ S.member (pageAbsoluteFSPath pg) keptPaths ]
        removedUIDs = map pageUID removedPages
        pagesIndexClean = DI.removeMany (RDI.visibleIndex $ pagesIndex db) removedUIDs
        searchEngineClean = foldr deleteDoc (searchEngine db) removedUIDs
    (loaded, failed) <- loadPages toReload
    -- the pages of the index keep their uid
    resolved <- resolveUids logger' writable contentDir'
                  (S.fromList $ map pageUID $ DI.documentsList pagesIndexClean)
                  (sortOn (pageAbsoluteFSPath . loadedPage) loaded)
    let cmc = customMetaConfig db
        texts = [ (pageAbsoluteFSPath pg, writePage cmc h (pageBody pg))
                | (pg, Just h) <- resolved ]
    written <- if null texts then return M.empty
               else M.fromList <$> writePageFiles logger' contentDir' "uid assigned to" texts
    -- the time of a written file is read again, so that it is not reloaded
    inserted <- fmap concat $ forM resolved $ \(pg, _) ->
      case M.lookup (pageAbsoluteFSPath pg) written of
        Nothing -> return [pg]
        Just (Left _) -> return []
        Just (Right ()) -> do
          mtE <- try $ D.getModificationTime (pageAbsoluteFSPath pg)
          return [either (\(_ :: IOException) -> pg) (\mt -> pg { pageMTime = mt }) mtE]
    let indexRead = DI.insertMany pagesIndexClean inserted
        -- a file that is not loaded has no page in the index: it is loaded
        -- again at each reload, so these are all the errors
        errors = [ loadError p (T.pack e) | (p, e) <- failed ]
                 ++ [ loadError p (T.pack $ "unable to write the uid of the page: " ++ e)
                    | (p, Left e) <- M.toList written ]
        newEngine = insertDocs inserted searchEngineClean
    -- the keywords of the pages read again, or of every page from time to
    -- time, as they depend on the other pages; given to these pages in the
    -- index, with the norm of their features for the related pages (see
    -- "Kiwi.Related")
    ((keywords, newIndex, full), t) <- timeIO $ do
      let (kw, computed, full') = updateKeywords (DI.documentsList indexRead) removedPages
                                                 inserted (dbKeywordsState db)
          idx = setKeywords cmc indexRead computed
      _ <- evaluate kw
      _ <- evaluate idx
      return (kw, idx, full')
    when full $ logger' L.Info $ T.pack $ "TF-IDF finished in " ++ printf "%.2f" t ++ "s"
    return db { dbGeneration = dbGeneration db + 1
              , dbSources = modes
              , loadErrors = sortOn (\(src, p, _) -> (src, p)) (errors ++ fileErrors)
              , sourceFiles = files
              , pagesIndex = RDI.whole newIndex
              , searchEngine = newEngine
              , dbKeywordsState = keywords }
  where
    dbPages = RDI.documentsList $ pagesIndex db
    loadedByPath = M.fromList [ (pageAbsoluteFSPath pg, pg) | pg <- dbPages ]

    -- unknown file, or modification time different from the one of its page
    -- (a removed file has no time, and is then reloaded: loadPage reports it)
    isModified path mt = case M.lookup path loadedByPath of
      Nothing -> True
      Just pg -> mt /= Just (pageMTime pg)

    -- pages that can not be loaded are ignored, with a warning. The files
    -- are read and parsed concurrently, one thread by capability, each one
    -- with a slice of the paths: the results, and so the logs, are in the
    -- order of the paths.
    loadPages paths = do
      n <- getNumCapabilities
      let size = max 1 $ (length paths + n - 1) `div` n
          slices [] = []
          slices ps = let (s, rest) = splitAt size ps in s : slices rest
      results <- concat <$> mapConcurrently
                   (mapM (\p -> (p,) <$> loadPage contentDir' p)) (slices paths)
      forM_ [ (p, e) | (p, Left e) <- results ] $ \(p, e) ->
        logger' L.Warn $ T.pack $ concat ["page ignored, ", p, ": ", e]
      -- the lang may have been detected from the content
      forM_ [ (p, l) | (p, Right l) <- results ] $ \(p, l) -> do
        let pg = loadedPage l
        logger' L.Debug $ T.pack $ concat ["page loaded, ", p, ": ", T.unpack (langName $ pageLang pg)]
        -- typos, or custom metadata not declared in kiwi.ini
        unless (null $ loadedUnknownKeys l) $ logger' L.Warn $ T.concat
          [ "unknown metadata, ", T.pack p, ": ", T.intercalate ", " (loadedUnknownKeys l) ]
        forM_ (loadedInvalidValues l) $ \(k, v) ->
          logger' L.Warn $ T.concat [ "invalid metadata value, ", T.pack p, ": "
                                    , k, ": ", v ]
      return ( [ l | (_, Right l) <- results ]
             , [ (p, e) | (p, Left e) <- results ] )

    -- the files and folders that are not read: hidden, or starting with '_'
    readName name = not (isDotFile name) && take 1 name /= "_"
    loadError path msg = let (source, rel) = pathInSource contentDir' path in (source, rel, msg)

    -- file may have been removed since directory listing : no mtime, it
    -- will then be reported by loadPage
    addMTime path = do
      mtE <- try $ D.getModificationTime path
      return (path, either (\(_ :: IOException) -> Nothing) Just mtE)

    loadPage :: FP.FilePath -> FP.FilePath -> IO (Either String Loaded)
    loadPage cd fullPath =
      let source = sourceOfPath cd fullPath
          md = defaultMeta db
          cmc = customMetaConfig db
          sc = sourceConfig (sourcesConfig db) source
      in loadPageIO fullPath source md cmc sc


-- | The source of a file of the content folder (its absolute path), and its
-- path from the top of the source
pathInSource :: FP.FilePath -> FP.FilePath -> (SourceName, FP.FilePath)
pathInSource contentDir' path =
  let source = sourceOfPath contentDir' path
  in (source, FP.makeRelative (sourceDir contentDir' source) path)

-- | The mode of each source (folders of the content folder, given): read-only
-- when its config says so, or when its folder is not the top of a git
-- repository (logged)
sourceModes :: L.Logger -> [SourceConfig] -> [FP.FilePath] -> IO (M.Map SourceName SourceMode)
sourceModes logger' configs dirs = fmap M.fromList $ forM dirs $ \dir -> do
  let source = T.pack (FP.takeFileName dir)
      configured = maybe False scReadOnly $ sourceConfig configs source
  repo <- if configured then return False else Git.isRepositoryRoot dir
  unless (configured || repo) $ logger' L.Warn $ T.concat
    [ "source ", source, ": its folder is not the top of a git repository, read-only" ]
  return (source, if repo then WriteAllowed else ReadOnly)

-- | The files of the sources (absolute paths) sorted out: the pages, the
-- files that kiwi serves (see 'Files.servablePath'), with their source and
-- their path from the top of their source, and the files ignored, with the
-- reason
sortPaths :: FP.FilePath -> [FP.FilePath] -> ([FP.FilePath], [(SourceName, FP.FilePath)], [(FP.FilePath, String)])
sortPaths contentDir' paths = (pages, servable, map whyNotPage badPages ++ [ (p, temporary) | p <- excluded ])
  where
    -- the conflict copies of syncthing are not pages: they would take the
    -- uid of their page, or get a new one
    conflictCopy = Files.isConflictCopy . T.pack . FP.takeFileName
    isPage p = isValidMdFilename (FP.takeFileName p) && not (conflictCopy p)
    (pages, others) = partition isPage paths
    isPageExt p = FP.takeExtension p `elem` [".md", ".markdown"]
    -- the other files (images…) are not pages
    (badPages, files) = partition isPageExt others
    (servableFiles, excluded) =
      partition (Files.servablePath . map T.pack . FP.splitDirectories . snd . pathInSource contentDir') files
    servable = map (pathInSource contentDir') servableFiles
    whyNotPage p
      | conflictCopy p = (p, "conflict copy of syncthing")
      | otherwise = (p, "a page file name starts with a letter or a digit, and ends with .md or .markdown")
    temporary = "temporary or backup file (see the README)"


-- | The loaded pages (in this order), each one with a uid unique in its
-- source, given the uids already used: a page keeps the uid of its file when
-- it is valid and not used, else it gets a new one, with a header to write
-- (that of the file, with this uid), when kiwi writes in its source (see
-- 'SourceMode'); in a read-only source, it is left out. The uid replaced,
-- if any, goes to the previous-uids.
resolveUids :: L.Logger -> (T.Text -> Bool) -> FP.FilePath -> S.Set PageUID -> [Loaded] ->
               IO [(Page, Maybe MetaData)]
resolveUids _ _ _ _ [] = return []
resolveUids logger' writable contentDir' used (l : ls) = do
  let pg = loadedPage l
      path = pageAbsoluteFSPath pg
      header = loadedHeader l
      source = sourceOfPath contentDir' path
  case metaUid header of
    Just u | isValidUid u, not (S.member (source, u) used) -> next u Nothing
    fileUid | not (writable source) -> do
      logger' L.Debug $ T.concat
        [ "page ignored, ", T.pack path, ": "
        , maybe "no uid" (\u -> "uid " <> u <> if isValidUid u then " already used" else " invalid") fileUid
        , " in a read-only source" ]
      resolveUids logger' writable contentDir' used ls
    fileUid -> do
      u <- newUid source
      former <- case fileUid of
        Just old -> do
          logger' L.Warn $ T.concat
            [ "uid ", old, if isValidUid old then " already used" else " invalid"
            , ", ", T.pack path, ": new uid ", u ]
          return [old]
        Nothing -> do
          logger' L.Debug $ T.concat [ "uid assigned, ", T.pack path, ": ", u ]
          return []
      let previous = fromMaybe [] (metaPreviousUids header)
          previous' = previous ++ filter (`notElem` previous) former
          -- no empty previous-uids
          previousM = if null previous' then metaPreviousUids header else Just previous'
      next u (Just header { metaUid = Just u, metaPreviousUids = previousM })
  where
    next uid newHeader = do
      let source = sourceOfPath contentDir' (pageAbsoluteFSPath $ loadedPage l)
          pg = loadedPage l
          pg' = pg { pageUID = (source, uid)
                   , pagePreviousUids = maybe (pagePreviousUids pg)
                                              (fromMaybe [] . metaPreviousUids) newHeader }
      ((pg', newHeader) :) <$> resolveUids logger' writable contentDir' (S.insert (source, uid) used) ls
    newUid source = freshUid (\u -> S.member (source, u) used)

-- | Writes these texts of page files (see 'writePageFile'), of sources
-- where kiwi writes, and the result for each file. The files of each source
-- that differ from their last commit are first committed as they are (when
-- this commit fails, none of them is written), and the files written are
-- then committed, with the message "Kiwi: WHAT N pages". The failures are
-- logged, as errors for the writes (an issue of the system).
writePageFiles :: L.Logger -> FP.FilePath -> T.Text -> [(FP.FilePath, T.Text)] ->
                  IO [(FP.FilePath, Either String ())]
writePageFiles logger' contentDir' what texts = fmap concat $
  forM (M.toList $ groupMap [ (sourceOf p, x) | x@(p, _) <- texts ]) $
    \(source, ts) -> do
      let root = sourceDir contentDir' source
      pre <- commitByKiwi logger' root "Kiwi: pre-update commit of" (countText (length ts) "page") (map fst ts)
      results <- case pre of
        Left e -> return [ (p, Left $ "not committed before its write: " ++ e) | (p, _) <- ts ]
        Right () -> forM ts $ \(p, t) ->
          (p,) . first (\(e :: IOException) -> show e) <$> try (writePageFile p t)
      forM_ [ (p, e) | (p, Left e) <- results ] $ \(p, e) ->
        logger' L.Error $ T.pack $ concat [ "unable to write the file ", p, ": ", e ]
      let ok = [ p | (p, Right ()) <- results ]
      unless (null ok) $ do
        logger' L.Info $ T.concat [ what, " ", countText (length ok) "page" ]
        void $ commitByKiwi logger' root (T.concat ["Kiwi: ", what]) (countText (length ok) "page") ok
      return results
  where sourceOf = sourceOfPath contentDir'

-- | "N WHAT", N being the number of items

-- | Commits these files of the source whose folder is given, with the
-- message "PREFIX COUNT" (see 'Git.commitFiles'); the commit and the
-- failure are logged
commitByKiwi :: L.Logger -> FP.FilePath -> T.Text -> T.Text -> [FP.FilePath] -> IO (Either String ())
commitByKiwi logger' root prefix n paths = Git.commitFiles root paths "Kiwi" (T.concat [prefix, " ", n]) >>= \case
  Left e -> do
    logger' L.Warn $ T.pack $ concat [ "files not committed: ", e ]
    return $ Left e
  Right committed -> do
    unless (null committed) $ logger' L.Info $ T.concat
      [ prefix, ": ", tshow (length committed), " files committed" ]
    return $ Right ()


-- | The files of the sources that are not pages, given as (source, path
-- from the top of the source), each one with a uid unique in its source
-- (see "Kiwi.Files"): a file keeps the uid of its name when it is not used,
-- else it gets a new one, and is renamed. The files of the given table (the
-- previous load) that keep their path are considered first, then the others
-- in the order of their paths: a copy of a file gets a new uid, not the
-- file. In a source where kiwi writes, the files renamed are committed,
-- first as they are (when this commit fails, none of them is renamed), then
-- renamed, as for the pages (see 'writePageFiles'); in a read-only source,
-- the files that would be renamed are left out. Returns the table of the
-- files, and the files that could not be renamed (they have no uid), as
-- load errors.
resolveFiles :: L.Logger -> (T.Text -> Bool) -> FP.FilePath -> M.Map FileKey FP.FilePath ->
                [(T.Text, FP.FilePath)] ->
                IO (M.Map FileKey FP.FilePath, [(SourceName, FP.FilePath, T.Text)])
resolveFiles logger' writable contentDir' previous files = do
  assigned <- assign S.empty $ known ++ others
  let (renames, leftOut) = partition (\((source, _), _, _) -> writable source)
                             [ x | x@(_, path, new) <- assigned, path /= new ]
      full (source, _) path = sourceDir contentDir' source FP.</> path
  forM_ leftOut $ \(k, path, _) -> logger' L.Debug $ T.pack $ concat
    [ "file ignored, ", full k path, ": no uid, or a uid used, in a read-only source" ]
  results <- fmap concat $
    forM (M.toList $ groupMap [ (fst k, x) | x@(k, _, _) <- renames ]) $
      \(source, rs) -> do
        let root = sourceDir contentDir' source
        pre <- commitByKiwi logger' root "Kiwi: pre-update commit of" (countText (length rs) "file")
                           [ full k p | (k, p, _) <- rs ]
        results <- forM rs $ \(k, path, new) -> do
          let target = full k new
          exists <- D.doesPathExist target
          r <- case pre of
            Left e -> return $ Left $ "not committed before its rename: " ++ e
            Right () | exists -> return $ Left "the new name is already used"
                     | otherwise -> first (\(e :: IOException) -> show e) <$>
                                      try (D.renamePath (full k path) target)
          case r of
            Left e -> logger' L.Error $ T.pack $ concat
                        [ "unable to rename the file ", full k path, ": ", e ]
            Right () -> logger' L.Debug $ T.concat [ "uid assigned, ", T.pack (full k new) ]
          return (k, path, new, r)
        let ok = [ (k, path, new) | (k, path, new, Right ()) <- results ]
        logger' L.Info $ T.concat [ "uid assigned to ", countText (length ok) "file" ]
        unless (null ok) $ void $
          commitByKiwi logger' root "Kiwi: uid assigned to" (countText (length ok) "file")
                      (concat [ [full k path, full k new] | (k, path, new) <- ok ])
        return results
  let failed = S.fromList $ [ k | (k, _, _, Left _) <- results ] ++ [ k | (k, _, _) <- leftOut ]
  return ( M.fromList [ (k, new) | (k, _, new) <- assigned, not (S.member k failed) ]
         , [ (fst k, path, T.pack $ "unable to rename the file to give it a uid: " ++ e)
           | (k, path, _, Left e) <- results ] )
  where
    nameUid path = T.pack <$> Files.fileUid (FP.takeFileName path)
    (known, others) = partition (\(source, path) -> case nameUid path of
                                   Just u -> M.lookup (source, u) previous == Just path
                                   Nothing -> False)
                                (sortOn id files)
    assign _ [] = return []
    assign used ((source, path) : fs) = case nameUid path of
      Just u | not (S.member (source, u) used) ->
        (((source, u), path, path) :) <$> assign (S.insert (source, u) used) fs
      _ -> do
        u <- newUid used source
        let new = FP.replaceFileName path $ Files.withFileUid (T.unpack u) (FP.takeFileName path)
        (((source, u), path, new) :) <$> assign (S.insert (source, u) used) fs
    newUid used source = freshUid (\u -> S.member (source, u) used)


-- | The links to pages that are not in the index, with the page of each one,
-- by file path of the page then target. Given the index restricted to the
-- pages a user can read, the links that are broken for this user.
brokenLinks :: RDI.RestrictedDocIndex Page PageUID MetaField DocIndexKey -> [(Page, PageUID)]
brokenLinks idx =
  [ (pg, uid) | pg <- sortOn pageAbsoluteFSPath $ RDI.documentsList idx
              , uid <- nubSort $ pageLinks pg
              , isNothing $ RDI.findDoc idx uid ]


emptyPagesDB :: MetaData -> [CustomMetaConfig] -> [SourceConfig] -> PagesDB
emptyPagesDB md cmc sc =
    PagesDB { defaultMeta = md
            , customMetaConfig = cmc
            , sourcesConfig = sc
            , dbSources = M.empty
            , dbGeneration = 0
            , loadErrors = []
            , sourceFiles = M.empty
            , pagesIndex = RDI.whole $ DI.empty pageUID (pageExtractKeys cmc)
            , searchEngine = initPageSearchEngine
            , dbKeywordsState = emptyKeywords }


pageExtractKeys :: [CustomMetaConfig] -> [DI.Field Page MetaField DocIndexKey]
pageExtractKeys cmc = [ mkField FieldSource KeyText ((:[]) . fst . pageUID)
                      , mkField FieldTag KeyText extractTags
                      , mkField FieldAccess KeyText (map fst . pageAccess)
                      , mkField FieldLink KeyPairText pageLinks
                      , mkField FieldFile KeyPairText (\p -> map (fst (pageUID p),) (pageFiles p))
                      , mkField FieldLang KeyLang ((:[]) . pageLang)
                      , mkField FieldArchive KeyBool ((:[]) . pageArchive)
                      , mkField FieldKeyword KeyText (map keywordStem . pageKeywords)
                      ] ++
                      map mkCustomField cmc
  where
    mkCustomField c =
      let fld = (FieldCustom (cmcName c))
          keys = \p -> fromMaybe [] $ findCmv (cmcName c) p
      in DI.Field fld keys
    findCmv n p = cmdKeys <$> find (\cmd -> cmdName cmd == n) (pageCustomMeta p)

-- | The pages of the index with these keywords (by page), and the norm of
-- their features for the related pages (see 'withKeywords'): only the
-- keywords are indexed again
setKeywords :: [CustomMetaConfig] -> DI.DocIndex Page PageUID MetaField DocIndexKey
            -> M.Map PageUID [Keyword] -> DI.DocIndex Page PageUID MetaField DocIndexKey
setKeywords cmc idx0 = M.foldlWithKey' set idx0
  where
    set idx uid ks = case DI.findDoc idx uid of
      Just p -> DI.updateField idx FieldKeyword (withKeywords cmc (DI.docFieldKeys idx) ks p)
      Nothing -> idx

extractTags :: Page -> [TagId]
extractTags p = concatMap expandSubTags $ pageTags p
  where expandSubTags = map segmentsToTag . tagSubSegments

mkField :: (Ord keyRaw) =>
           field ->
           (keyRaw -> key) ->
           (doc -> [keyRaw]) ->
           DI.Field doc field key
mkField fld mkKey extract = DI.Field fld (\doc -> map mkKey $ nubSort $ extract doc)
