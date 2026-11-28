{-# LANGUAGE MultiWayIf #-}

-- | Writing of the page files changed by a user: the browser editor, and
-- the API. A change (see 'Kiwi.Edit.Change') is checked and written under the
-- lock of the reloads, with git commits, then the pages are reloaded.
--
-- Each function that changes the files of a source gets the account that
-- writes ('Login': an anonymous user never writes, "public" is read only),
-- and checks, under the lock (see 'underLock'), on the pages as they are
-- then, all that the write needs, in this order: the source (see
-- 'writableSource'), the right of the account, the version read (its hash).
-- The handlers check before, with the same functions of "Kiwi.Auth", only
-- to give the right answer (404, 401, 403) and to show their forms.
module Kiwi.Write
  ( readPageFile
  , freshPage
  , updatePage
  , createPage
  , Placement (..)
  , suggestFolder
  , sourceFolders
  , inboxFolder
  , deletePage
  , orphanFiles
  , receiveFile
  , FilePlace (..)
  , filesFolder
  , addFile
  , deleteFile
  , ScriptMode (..)
  , ScriptRun (..)
  , runMetaScript
  , metaScriptResult
  ) where

import           Control.Concurrent.MVar (withMVar)
import           Control.Exception (IOException, bracketOnError, try)
import           Control.Monad (foldM, forM, forM_, unless, when)
import           Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import           Data.Bifunctor (first)
import           Data.Containers.ListUtils (nubOrd)
import           Data.Either (isLeft)
import qualified Data.List as L
import           Data.Maybe (fromMaybe, isJust)
import           Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import           Data.IORef (atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import qualified System.Directory as D
import qualified System.FilePath as FP
import qualified System.IO as IO

import qualified Kiwi.Auth as Auth
import qualified Kiwi.Edit as Edit
import qualified Kiwi.Files as Files
import qualified Kiwi.Git as Git
import qualified Kiwi.Keywords as Keywords
import qualified Kiwi.Log as L
import qualified Kiwi.PagesDB as DB
import           Kiwi.Meta (clearMeta, freshUid, randomUid, splitPage, writeHeader, writePage)
import qualified Kiwi.MetaScript as MS
import           Kiwi.Pandoc (Loaded (..), checkPageText, pageFromText)
import qualified Kiwi.Related as Related
import qualified Kiwi.Tags as Tags
import qualified Kiwi.Url as Url
import qualified Kiwi.Utils as U
import           Kiwi.Types
import qualified Utils.DocIndex.Restricted as RDI
import           Kiwi.Utils (tshow)


-- | Text and bytes of a page file
readPageFile :: FilePath -> IO (Either String (BS.ByteString, T.Text))
readPageFile path = do
  r <- try $ BS.readFile path
  return $ case r of
    Left e -> Left $ "unable to read " ++ path ++ ": " ++ show (e :: IOException)
    Right bytes -> either (const $ Left $ path ++ " is not a valid UTF-8 file")
                          (\t -> Right (bytes, t)) (TE.decodeUtf8' bytes)

-- | The page as its file is now: when the file changed since the page was
-- loaded (its modification time is another one, or it can no longer be
-- read), outside of kiwi (an editor, a synchronization), the pages are
-- reloaded first, under the lock of the reloads, and the page is the one of
-- this uid after the reload, if any (none when its file was removed, no
-- longer loads, or has another uid). Without change, the cost is one stat
-- of the file.
freshPage :: ServerState -> Page -> IO (Maybe Page)
freshPage ss p = do
  changed <- fileChanged p
  if not changed then return (Just p) else withMVar (pagesDBLock ss) $ \_ -> do
    -- another reload may have read the file meanwhile
    current <- loaded
    case current of
      Just p' -> do
        changed' <- fileChanged p'
        if changed' then DB.reloadPages ss >> loaded else return current
      Nothing -> return Nothing
  where
    loaded = (\db -> RDI.findDoc (pagesIndex db) (pageUID p)) <$> readIORef (pagesDB ss)
    fileChanged q = do
      r <- try $ D.getModificationTime (pageAbsoluteFSPath q)
      return $ either (\(_ :: IOException) -> True) (/= pageMTime q) r

-- | Writes the file of a page changed by an account with the write right on
-- it (a page gone is a conflict), when the change, given the right, applies
-- to the current file and the page of the new text loads (see
-- 'Edit.checkSave'), in a source where kiwi writes (see 'SourceMode'): its
-- changes made outside of kiwi, if any, are first committed by Kiwi (a
-- failure stops the save, see 'preCommit'), and the new file is committed by
-- the user (a failure is only logged). The pages are then reloaded. The
-- check, the commits, the write and the reload hold the lock of the reloads.
-- The message, if any, is added to the one of the commit (see
-- 'commitMessage'). The result is the text of the written file, and what
-- the change tells (see 'Edit.Change').
updatePage :: ServerState -> Login -> Maybe T.Text -> PageUID -> Edit.Change a ->
              IO (Either Edit.SaveFailure (T.Text, a))
updatePage ss login messageM uid change = underLock ss $ \db -> do
  writableSource db (fst uid)
  p <- maybe (throwError Edit.SaveConflict) return $ RDI.findDoc (pagesIndex db) uid
  level <- case Auth.pageAccessLevel db (Just login) p of
    Just l | l >= AccessWrite -> return l
    _ -> throwError $ Edit.SaveForbidden "the account can not write this page"
  let path = pageAbsoluteFSPath p
  file <- withExceptT Edit.SaveFailed $ ExceptT $ readPageFile path
  (text, r) <- liftEither $ Edit.checkSave (contentDir ss) db level change path file
  preCommit ss (fst uid) (pageMessage ss "Pre-update commit of " uid Nothing) [path]
  io $ Edit.writePageFile path text
  liftIO $ do
    logger ss L.Info $ T.pack $ concat [ "page saved by ", T.unpack (loginUser login), ": ", path ]
    commitAs ss login (fst uid) (pageMessage ss "Edit " uid messageM) [path]
    DB.reloadPages ss
  return (text, r)

-- | The folder of the new pages that kiwi does not file elsewhere (see
-- 'kiwiFolder'), at the top of each source; its pages do not vote
inboxFolder :: FilePath
inboxFolder = "INBOX"

-- | Where a new page goes (see 'createPage')
data Placement
  -- | in the folder chosen by kiwi (see 'kiwiFolder'), named after its title
  = KiwiPlaced
  -- | in this folder (from the top of the source, "" for the top; Nothing:
  -- INBOX), under this name (without extension; Nothing: after its title):
  -- the admins only
  | AdminPlaced (Maybe FilePath) (Maybe FilePath)
  deriving (Eq, Show)

-- | The folder (from the top of the source) where kiwi files a new page of a
-- source: the folder chosen by the pages of the source that look like it
-- (see 'Related.newPageFolder'), every page of the source, whatever the
-- account, but those at the top of the source, in INBOX or archived, which
-- do not vote; else INBOX, and INBOX always with new-page-auto-location: no
-- in the section of the source. The page is not in the index: its keywords
-- are computed with the numbers of the last load.
kiwiFolder :: FilePath -> PagesDB -> SourceName -> Page -> FilePath
kiwiFolder contentDir' db source p
  | not auto = inboxFolder
  | otherwise = fromMaybe inboxFolder $ Related.newPageFolder cmc idx folderOf p'
  where
    cmc = customMetaConfig db
    auto = maybe True scAutoLocation $ sourceConfig (sourcesConfig db) source
    idx = RDI.narrow (pagesIndex db) (U.qOnly FieldSource source)
    keywords = Keywords.newPageKeywords (dbKeywordsState db) (RDI.cardinal $ pagesIndex db) p
    p' = Related.withKeywords cmc (RDI.docFieldKeys idx) keywords p
    folderOf q =
      case FP.splitDirectories (FP.takeDirectory (U.pageInSource contentDir' q)) of
        d : _ | d `elem` [".", inboxFolder] || pageArchive q -> Nothing
        segs -> Just (FP.joinPath segs)

-- | The folders of a source that hold pages (every page, whatever the
-- account), from its top, their parents included, the top left out
sourceFolders :: FilePath -> PagesDB -> SourceName -> [FilePath]
sourceFolders contentDir' db source = S.toList $ S.fromList
  [ FP.joinPath (take n segs)
  | p <- RDI.documentsList (RDI.narrow (pagesIndex db) (U.qOnly FieldSource source))
  , let segs = FP.splitDirectories $ FP.takeDirectory $ U.pageInSource contentDir' p
  , segs /= ["."], n <- [1 .. length segs] ]

-- | The page of the text of a new page of a source (header and content),
-- over the defaults of the config and of the source, before it is written
newPage :: ServerState -> PagesDB -> SourceName -> T.Text -> IO (Either String Page)
newPage ss db source text = do
  now <- Time.getCurrentTime
  let scM = sourceConfig (sourcesConfig db) source
      path = U.sourceDir (contentDir ss) source FP.</> "new page.md"
  return $ loadedPage <$> pageFromText path now text source (defaultMeta db) (customMetaConfig db) scM

-- | The folder (from the top of the source) where kiwi would file a new
-- page of a source, from its text (header and content, see 'kiwiFolder');
-- Left when the text is not a page
suggestFolder :: ServerState -> SourceName -> T.Text -> IO (Either String FilePath)
suggestFolder ss source text = do
  db <- readIORef (pagesDB ss)
  fmap (kiwiFolder (contentDir ss) db source) <$> newPage ss db source text

-- | Creates a page in a source (its folder must exist) for a user, from its
-- text as written by an editor (header and content; the keys that the user
-- can not set are ignored, see 'Edit.protectedKeys'): Kiwi gives it a new
-- uid, and writes it where the placement says (see 'Placement'; the path
-- from the top of the source must be valid, see 'Edit.validPagePath'; its
-- folders are made). When the name is taken, " (2)", " (3)"... is added to
-- it. The files that the page links, in INBOX (not its sub-folders), that no
-- other page links (sent by the form of a new page) follow it into its
-- folder, in the same commit. The user
-- must have the write right on the page, by its access (the one of the
-- source, or of the header for an admin), and kiwi must write in the source
-- (see 'SourceMode'). The page is committed (a failure is only logged) and
-- the pages are reloaded, under the lock of the reloads. The message, if
-- any, is added to the one of the commit. The result is the uid of the page
-- and the path of its file, from the top of the source.
createPage :: ServerState -> Login -> Maybe T.Text -> SourceName -> Placement -> T.Text ->
              IO (Either Edit.SaveFailure (PageUID, FilePath))
createPage ss login messageM source placement sent = underLock ss $ \db -> do
  let cmc = customMetaConfig db
      admin = Auth.loginIsAdmin (Just login)
  exists <- liftIO $ D.doesDirectoryExist top
  unless exists $ throwError $ Edit.SaveInvalid $ "no source " ++ T.unpack source
  writableSource db source
  (sentHeader, content) <- liftEither $ first Edit.SaveInvalid $ splitPage cmc sent
  uid <- liftIO $ newUid db
  let level = if admin then AccessAdmin else AccessWrite
      header = (clearMeta (Edit.protectedKeys level) sentHeader) { metaUid = Just uid }
      text = writePage cmc header content
      title = fromMaybe "" (metaTitle header)
  p <- ExceptT $ first Edit.SaveInvalid <$> newPage ss db source text
  unless (Auth.accessLevel (Just login) (pageAccess p) >= Just AccessWrite) $
    throwError $ Edit.SaveForbidden $ "the account can not write a page of this access in "
                                      ++ T.unpack source
  rel <- case placement of
    KiwiPlaced -> return (kiwiFolder (contentDir ss) db source p FP.</> Edit.titleFileName title)
    AdminPlaced folderM nameM
      | not admin -> throwError $ Edit.SaveForbidden
                       "only the admins choose the folder of a new page"
      | otherwise -> do
          let name = maybe (Edit.titleFileName title) withoutExt nameM
              rel = case fromMaybe inboxFolder folderM of
                "" -> name
                folder -> folder FP.</> name
          unless (Edit.validPagePath rel && maybe True (notElem '/') nameM) $
            throwError $ Edit.SaveInvalid $ "invalid path " ++ rel
          return rel
  path <- liftIO $ freePath (top FP.</> rel)
  io $ do
    D.createDirectoryIfMissing True (FP.takeDirectory path)
    Edit.writeNewPageFile path text
  liftIO $ do
    logger ss L.Info $ T.pack $ concat [ "page created by ", T.unpack (loginUser login), ": ", path ]
    moved <- followingFiles db (FP.takeDirectory $ FP.makeRelative top path) p
    commitAs ss login source (pageMessage ss "Create " (source, uid) messageM)
      (path : concat [ [top FP.</> old, top FP.</> new] | (old, new) <- moved ])
    DB.reloadPages ss
  return ((source, uid), FP.makeRelative top path)
  where
    top = U.sourceDir (contentDir ss) source
    -- the files that follow a new page into its folder (from the top of the
    -- source, "." for the top): those that it links, in INBOX, that no other
    -- page links (the files sent by the form of a new page), under the same
    -- name, when it is free; their former and new paths
    followingFiles db dir p
      | dir == inboxFolder = return []
      | otherwise = fmap concat $ forM files $ \(u, old) -> do
          let new = FP.normalise $ dir FP.</> FP.takeFileName old
          taken <- D.doesPathExist (top FP.</> new)
          if taken then return [] else do
            r <- try $ D.renameFile (top FP.</> old) (top FP.</> new)
            case r of
              Left e -> [] <$ logger ss L.Warn (T.pack $ concat
                          [ "file ", T.unpack source, ":", T.unpack u, " not moved: ", show (e :: IOException) ])
              Right () -> return [(old, new)]
      where files = [ (u, old) | u <- U.nubSort (pageFiles p)
                               , Just old <- [M.lookup (source, u) (sourceFiles db)]
                               , FP.takeDirectory old == inboxFolder
                               , null $ RDI.query (pagesIndex db) (U.qOnly FieldFile (source, u)) ]
    -- a name given with the extension of a page
    withoutExt n = if FP.takeExtension n `elem` [".md", ".markdown"] then FP.dropExtension n else n
    newUid db = freshUid (\u -> isJust (RDI.findDoc (pagesIndex db) (source, u)))
    -- the first name not taken: NAME.md, NAME (2).md...
    freePath base = go (1 :: Int)
      where go n = do
              let p = (if n == 1 then base else base ++ " (" ++ show n ++ ")") FP.<.> "md"
              taken <- (||) <$> D.doesPathExist p <*> D.doesPathExist (p FP.-<.> "markdown")
              if taken then go (n + 1) else return p


-- | Deletes the file of a page for a user with the admin right on the page,
-- when it has not changed since it was read (this hash), with the files of
-- these uids, which only this page must link (see 'orphanFiles'), in a
-- source where kiwi writes (see 'SourceMode'): their changes made outside of
-- kiwi, if any, and those not tracked yet are first committed by Kiwi (a
-- failure stops the deletion, see 'preCommit'), so that they stay in its
-- history; the deletion is then committed by the user
-- (a failure is only logged), with the message, if any (see
-- 'commitMessage'), and the files deleted with the page. The pages are then
-- reloaded. All of it holds the lock of the reloads. A page or a file that
-- changed meanwhile (other hash, page gone, file linked by another page) is
-- a conflict.
deletePage :: ServerState -> Login -> Maybe T.Text -> PageUID -> T.Text -> [T.Text] ->
              IO (Either Edit.SaveFailure ())
deletePage ss login messageM uid@(source, pId) hash fileUids =
  underLock ss $ \db -> do
    writableSource db source
    p <- maybe (throwError Edit.SaveConflict) return $ RDI.findDoc (pagesIndex db) uid
    unless (Auth.pageAccessLevel db (Just login) p >= Just AccessAdmin) $
      throwError $ Edit.SaveForbidden "the account can not delete this page"
    let path = pageAbsoluteFSPath p
        top = U.sourceDir (contentDir ss) source
        orphans = M.fromList (orphanFiles db p)
    (bytes, _) <- withExceptT Edit.SaveFailed $ ExceptT $ readPageFile path
    when (Edit.fileHash bytes /= hash) $ throwError Edit.SaveConflict
    files <- forM (U.nubSort fileUids) $ \u ->
      maybe (throwError Edit.SaveConflict) (return . (top FP.</>)) (M.lookup u orphans)
    let paths = path : files
        ref = T.concat [source, ":", pId]
        user = loginUser login
        rel = FP.makeRelative top
    preCommit ss source (pageMessage ss "Pre-delete commit of " uid Nothing) paths
    -- the files first: a failure keeps the page, which links them
    (removed, failure) <- liftIO $ removeAll (files ++ [path])
    liftIO $ do
      forM_ removed $ \f -> logger ss L.Info $ T.pack $ concat [ "deleted by ", T.unpack user, ": ", f ]
      let message = commitMessage (kiwiLine ss $ T.concat ["Delete ", ref, " ", pageTitle p])
                                  messageM <>
                    T.concat [ "\n\nFiles deleted:\n" <> T.unlines [ "- " <> T.pack (rel f) | f <- deletedFiles ]
                             | let deletedFiles = filter (/= path) removed, not (null deletedFiles) ]
      unless (null removed) $ commitAs ss login source message removed
      DB.reloadPages ss
    maybe (return ()) (throwError . Edit.SaveFailed) failure
  where
    -- the files removed, until a failure
    removeAll [] = return ([], Nothing)
    removeAll (f : fs) = try (D.removeFile f) >>= \case
      Left e -> return ([], Just $ "unable to delete " ++ f ++ ": " ++ show (e :: IOException))
      Right () -> (\(done, failure) -> (f : done, failure)) <$> removeAll fs

-- | The files that this page links, and that no other page links (whatever
-- their access, archives included): uid, and path from the top of the source
orphanFiles :: PagesDB -> Page -> [(T.Text, FilePath)]
orphanFiles db p =
  [ (u, path) | u <- U.nubSort (pageFiles p)
              , Just path <- [M.lookup (source, u) (sourceFiles db)]
              , all ((== pageUID p) . pageUID) $
                  RDI.query (pagesIndex db) (U.qOnly FieldFile (source, u)) ]
  where source = fst (pageUID p)

-- | Writes the chunks of a file sent by a user (the editor, until an empty
-- chunk) to a new temporary file of this folder, at most this many bytes:
-- Nothing (and no file) when there are more. Its name starts with '_', so
-- that the loader ignores it until 'addFile' gives it its name. It is
-- removed on an exception (a client gone…), which goes on.
receiveFile :: FilePath -> Integer -> IO BS.ByteString -> IO (Maybe FilePath)
receiveFile dir maxSize next = do
  suffix <- randomUid
  let tmp = dir FP.</> ("_kiwi-upload-" ++ T.unpack suffix)
      copy h n = do
        chunk <- next
        let n' = n + fromIntegral (BS.length chunk)
        if | BS.null chunk -> return True
           | n' > maxSize -> return False
           | otherwise -> BS.hPut h chunk >> copy h n'
  bracketOnError (IO.openBinaryFile tmp IO.WriteMode) (\h -> IO.hClose h >> D.removeFile tmp) $ \h -> do
    complete <- copy h 0
    IO.hClose h
    if complete then return (Just tmp) else Nothing <$ D.removeFile tmp

-- | Where the files of an editor go: those of the editor of a page, in its
-- folder (the write right on the page), or those of the form of a new page
-- of a source, in its INBOX (the right to create a page there, see
-- 'Auth.canCreateIn')
data FilePlace = PageFiles PageUID | InboxFiles SourceName

-- | The folder of the files of an editor (see 'FilePlace'), from the top of
-- its source, when the account has the right to send files there: a page
-- gone is a conflict
filesFolder :: FilePath -> PagesDB -> Login -> FilePlace -> Either Edit.SaveFailure FilePath
filesFolder contentDir' db login place = case place of
  PageFiles uid -> case RDI.findDoc (pagesIndex db) uid of
    Nothing -> Left Edit.SaveConflict
    Just p | Auth.pageAccessLevel db (Just login) p >= Just AccessWrite ->
               Right $ FP.takeDirectory $ U.pageInSource contentDir' p
           | otherwise -> Left $ Edit.SaveForbidden "the account can not write this page"
  InboxFiles source
    | Auth.canCreateIn db (Just login) source -> Right inboxFolder
    | otherwise -> Left $ Edit.SaveForbidden "the account can not create a page in this source"

-- | The source of the files of an editor
placeSource :: FilePlace -> SourceName
placeSource (PageFiles (source, _)) = source
placeSource (InboxFiles source) = source

-- | Gives a file received by 'receiveFile' (this temporary path) this name in
-- the folder of the files of this editor (see 'filesFolder', checked again),
-- with a new uid (see 'Files.withFileUid'), in a source where kiwi writes
-- (see 'SourceMode'). The file is committed by
-- the user (a failure is only logged), and kiwi serves it, once a page links
-- it, without a reload of the pages. All of it holds the lock of the
-- reloads. The temporary file is removed on a failure. The result is the
-- uid of the file and its path from the top of the source.
addFile :: ServerState -> Login -> FilePlace -> FilePath -> FilePath ->
           IO (Either Edit.SaveFailure (T.Text, FilePath))
addFile ss login place name tmp = do
  r <- underLock ss $ \db -> do
    writableSource db source
    dir <- liftEither $ filesFolder (contentDir ss) db login place
    (uid, rel) <- liftIO $ newName db dir
    io $ D.renameFile tmp (top FP.</> rel)
    liftIO $ do
      logger ss L.Info $ T.pack $ concat [ "file added by ", T.unpack (loginUser login), ": ", top FP.</> rel ]
      commitAs ss login source (kiwiLine ss $ T.concat ["Add file ", source, ":", uid, " ", T.pack name])
        [top FP.</> rel]
      changeFiles ss (M.insert (source, uid) rel)
    return (uid, rel)
  when (isLeft r) $ U.removeQuietly tmp
  return r
  where
    source = placeSource place
    top = U.sourceDir (contentDir ss) source
    -- a uid of no file of the source, and a free path in the folder
    newName db dir = do
      u <- freshUid (\u -> M.member (source, u) (sourceFiles db))
      let rel = FP.normalise $ dir FP.</> Files.withFileUid (T.unpack u) name
      taken <- D.doesPathExist (top FP.</> rel)
      if taken then newName db dir else return (u, rel)

-- | Deletes a file of the source of an editor, for an account that can send
-- files from this editor (see 'filesFolder'), when no page links it (index of all the pages: 'SaveNotApplied'
-- otherwise, as for a file of this uid that no longer exists), in a source
-- where kiwi writes (see 'SourceMode'). The deletion is committed by the user
-- (a failure is only logged). All of it holds the lock of the reloads.
deleteFile :: ServerState -> Login -> FilePlace -> T.Text -> IO (Either Edit.SaveFailure ())
deleteFile ss login place uid = underLock ss $ \db -> do
  let source = placeSource place
  writableSource db source
  _ <- liftEither $ filesFolder (contentDir ss) db login place
  rel <- maybe (throwError $ Edit.SaveNotApplied "no file of this uid") return $
           M.lookup (source, uid) (sourceFiles db)
  unless (null $ RDI.query (pagesIndex db) (U.qOnly FieldFile (source, uid))) $
    throwError $ Edit.SaveNotApplied "a page links this file"
  let path = U.sourceDir (contentDir ss) source FP.</> rel
  io $ D.removeFile path
  liftIO $ do
    logger ss L.Info $ T.pack $ concat [ "file deleted by ", T.unpack (loginUser login), ": ", path ]
    commitAs ss login source
      (kiwiLine ss $ T.concat ["Delete file ", source, ":", uid, " ", T.pack (Files.servedName $ FP.takeFileName rel)])
      [path]
    changeFiles ss (M.delete (source, uid))

-- | Changes the files of the sources of the kiwi, under the lock of the
-- reloads, without reloading them: the pages that link them are rendered
-- again (new generation, see 'dbGeneration')
changeFiles :: ServerState -> (M.Map FileKey FilePath -> M.Map FileKey FilePath) -> IO ()
changeFiles ss f = atomicModifyIORef' (pagesDB ss) $ \db ->
  (db { sourceFiles = f (sourceFiles db), dbGeneration = dbGeneration db + 1 }, ())

-- | Applies the commands of a metadata script (see "Kiwi.MetaScript") to the
-- headers of the pages of their "pages" lines that the user can write,
-- archives included, in their order, all of them or none. A source of a
-- "pages" line that the user can not read, a SOURCE/* where the user can
-- write no page, a SOURCE/UID that the user can not write, a command that can
-- not apply to a page, a command on "*" or SOURCE/* pages that changes none
-- (a typo, most likely), or a change of "access" without the admin right on
-- the page stops everything. Unless only checked, the changed files are
-- written, committed in one commit whose message holds the script (after a
-- commit of their former changes, see 'updatePage'), and the pages are
-- reloaded, under the lock of the reloads. When only checked, the script
-- runs on the pages that the user can read, and the result tells those that
-- the user could not change (to prepare a script that an admin applies).
runMetaScript :: ServerState -> Login -> Maybe T.Text -> ScriptMode -> [MS.Command] ->
                 IO (Either Edit.SaveFailure ScriptRun)
runMetaScript ss login messageM mode cmds = underLock ss $ \db -> do
  let cmc = customMetaConfig db
      check = mode == CheckOnly
      canWrite p = Auth.pageAccessLevel db (Just login) p >= Just AccessWrite
  selections <- liftEither $ scriptPages db login mode cmds
  files <- fmap M.fromList $ forM (M.elems $ M.unions $ M.elems selections) $ \p -> do
    (_, text) <- withExceptT Edit.SaveFailed $ ExceptT $ readPageFile (pageAbsoluteFSPath p)
    (header, content) <- liftEither $ first (\e -> Edit.SaveFailed $ concat
                           [pageAbsoluteFSPath p, ": ", e]) $ splitPage cmc text
    return (pageUID p, (p, header, content))
  (final, done, admins) <- liftEither $ first Edit.SaveInvalid $
    applyScript db selections (M.map (\(_, h, _) -> h) files) cmds
  let changed = [ (p, writePage cmc h content)
                | (k, (p, original, content)) <- M.toList files
                , Just h <- [M.lookup k final]
                , writeHeader cmc h /= writeHeader cmc original ]
      refused = [ pageUID p | (p, _) <- changed, pageUID p `elem` admins
                , Auth.pageAccessLevel db (Just login) p < Just AccessAdmin ]
  unless (check || null refused) $ throwError $ Edit.SaveForbidden $
    "the account can not change the access of these pages: " ++ L.intercalate ", " (map scriptRef refused)
  forM_ changed $ \(p, text) ->
    liftEither $ first (\e -> Edit.SaveInvalid $ scriptRef (pageUID p) ++ ": " ++ e) $
      checkPageText (contentDir ss) db (pageAbsoluteFSPath p) text
  unless (check || null changed) $ do
    let changedSources = T.intercalate ", " $ U.nubSort $ map (fst . pageUID . fst) changed
        count = U.countText (length changed) "page"
        message = commitMessage (kiwiLine ss $ T.concat ["Metadata of ", changedSources, ": ", count]) messageM
                  <> "\n\n" <> T.unlines (MS.scriptText cmds)
        bySource = M.toList $ U.groupMap [ (fst (pageUID p), pageAbsoluteFSPath p) | (p, _) <- changed ]
    forM_ bySource $ writableSource db . fst
    forM_ bySource $ \(source, ps) ->
      preCommit ss source (kiwiLine ss $ "Pre-update commit of " <> U.countText (length ps) "page") ps
    forM_ changed $ \(p, text) ->
      io $ Edit.writePageFile (pageAbsoluteFSPath p) text
    liftIO $ do
      logger ss L.Info $ T.concat [ "metadata of ", count, " changed by ", loginUser login, " in ", changedSources ]
      forM_ bySource $ \(source, ps) -> commitAs ss login source message ps
      DB.reloadPages ss
  return ScriptRun { runChanged = length changed
                   , runCommands = reverse done
                   , runReadOnly = nubOrd $ [ pageUID p | (p, _) <- changed, not (canWrite p) ] ++ refused }

-- | Whether a metadata script is only checked, or applied
data ScriptMode = CheckOnly | Apply
  deriving (Eq, Show)

-- | A page in the errors of a script: SOURCE/UID
scriptRef :: PageUID -> String
scriptRef = T.unpack . Url.pageRefText

-- | The pages of each "pages" line of a script (by its line), among those
-- that the account can write (can read, when only checked), archives
-- included, or why a line can not be read (see 'runMetaScript')
scriptPages :: PagesDB -> Login -> ScriptMode -> [MS.Command] ->
               Either Edit.SaveFailure (M.Map Int (M.Map PageUID Page))
scriptPages db login mode cmds = fmap M.fromList $
  forM (L.nubBy (\a b -> MS.pagesLine a == MS.pagesLine b) $ map MS.commandPages cmds) $ \ps ->
    (,) (MS.pagesLine ps) <$> resolve ps
  where
    readable = RDI.query (pagesIndex db) (Auth.readableAnyArchiveQuery (Just login))
    byUid = M.fromList [ (pageUID p, p) | p <- readable ]
    canWrite p = Auth.pageAccessLevel db (Just login) p >= Just AccessWrite
    -- the pages that the account can change, or, when checked, those that
    -- it can read
    pool = if mode == CheckOnly then readable else filter canWrite readable
    sources = U.nubSort $ map (fst . pageUID) readable
    resolve ps = fmap (M.fromList . concat) $ forM (MS.pagesTargets ps) $ \t -> case t of
      MS.AllSources
        | null pool -> Left $ Edit.SaveForbidden $ lineAt n ++ "the account can change no page"
        | otherwise -> Right [ (pageUID p, p) | p <- pool ]
      MS.WholeSource s
        | s `notElem` sources -> Left $ Edit.SaveInvalid $ concat
            [ lineAt n, "no source ", T.unpack s, "; sources: "
            , T.unpack (T.intercalate ", " sources) ]
        | otherwise -> case [ (pageUID p, p) | p <- pool, fst (pageUID p) == s ] of
            [] -> Left $ Edit.SaveForbidden $ lineAt n ++ "the account can change no page of " ++ T.unpack s
            found -> Right found
      MS.OnePage s u -> case M.lookup (s, u) byUid of
        Nothing -> Left $ Edit.SaveInvalid $ lineAt n ++ "no page " ++ scriptRef (s, u)
        Just p | mode == CheckOnly || canWrite p -> Right [((s, u), p)]
               | otherwise -> Left $ Edit.SaveForbidden $
                   lineAt n ++ "the account can not change " ++ scriptRef (s, u)
      where n = MS.pagesLine ps
    lineAt n = "line " ++ show n ++ ": "

-- | The commands of a script applied in their order to the headers of the
-- pages of their "pages" line (see 'scriptPages'): the headers changed, the
-- pages changed by each command (the last command first), and the pages
-- whose access a command changed; or why a command can not apply (a command
-- on "*" or SOURCE/* that changes no page is an error)
applyScript :: PagesDB -> M.Map Int (M.Map PageUID Page) -> M.Map PageUID MetaData -> [MS.Command] ->
               Either String (M.Map PageUID MetaData, [(MS.Command, [Page])], [PageUID])
applyScript db selections headers0 = foldM step (headers0, [], [])
  where
    cmc = customMetaConfig db
    at c = "line " ++ show (MS.commandLine c) ++ ": " ++ T.unpack (MS.commandText c) ++ ": "
    step (headers, done, admins) c = do
      let ps = MS.commandPages c
          sel = M.findWithDefault M.empty (MS.pagesLine ps) selections
      results <- forM (M.keys sel) $ \k -> case M.lookup k headers of
        Nothing -> Right (k, Nothing)
        Just h -> (,) k <$> first (\e -> at c ++ scriptRef k ++ ": " ++ e) (MS.applyCommand cmc c h)
      let changed = [ (k, h') | (k, Just h') <- results ]
          hint ts = if null ts then "" else "; tags close to it: " ++ T.unpack (T.intercalate ", " ts)
          selSources = nubOrd $ map fst (M.keys sel)
      when (MS.hasWildcard ps && null changed) $ Left $ at c ++ "it changes no page" ++
        case (MS.commandField c, MS.commandOp c) of
          ("tags", MS.Move a _) -> hint (closeTags selSources a)
          ("tags", MS.Delete a) -> hint (closeTags selSources a)
          _ -> ""
      return ( M.union (M.fromList changed) headers
             , (c, [ p | (k, _) <- changed, Just p <- [M.lookup k sel] ]) : done
             , [ k | MS.commandField c == "access", (k, _) <- changed ] ++ admins )
    -- the tags of these sources close to a tag that no page has
    closeTags ss' t = take 5 $ nubOrd
      [ Tags.prettyTag x | s <- ss'
      , KeyText x <- RDI.getFieldKeys (RDI.narrow (pagesIndex db) (U.qOnly FieldSource s)) FieldTag
      , let l = T.toLower (lastSegment $ Tags.tagToSegments t)
      , not (T.null l), l `T.isInfixOf` T.toLower x ]
    lastSegment segs = if null segs then "" else last segs

-- | What a metadata script changed, or would change when checked
data ScriptRun = ScriptRun
  { runChanged :: Int                     -- ^ number of pages changed
  , runCommands :: [(MS.Command, [Page])] -- ^ the pages changed by each command
  , runReadOnly :: [PageUID]              -- ^ when checked, the pages changed that the
                                          -- account could not change (write right, or
                                          -- admin right for "access")
  }

-- | What a metadata script did (see 'runMetaScript'), or would do when only
-- checked: the number of pages changed, then the number of pages changed by
-- each command, with these pages when checked (at most 20 by command), those
-- that the account can not change marked "(read only)"
metaScriptResult :: ScriptMode -> ScriptRun -> [T.Text]
metaScriptResult mode r =
  (if check then T.concat ["check only, nothing written: ", pages (runChanged r), " would change"]
   else pages (runChanged r) <> " changed") :
  [ T.concat [ tshow (length ro), " of them read only for this account: an account that can \
               \change them must apply the script" ]
  | check, let ro = runReadOnly r, not (null ro) ] ++
  concat [ T.concat [ "line ", tshow (MS.commandLine c), ": ", MS.commandText c, ": "
                    , pages (length ps) ]
           : (if check then listed ps else [])
         | (c, ps) <- runCommands r ]
  where
    check = mode == CheckOnly
    pages n = U.countText n "page"
    listed ps = [ T.concat [ "  ", Url.pageRefText (pageUID p), " ", pageTitle p
                           , if pageUID p `elem` runReadOnly r then " (read only)" else "" ]
                | p <- take 20 ps ]
                ++ [ T.concat ["  ... and ", tshow (length ps - 20), " more"] | length ps > 20 ]

-- | Stops a write in a read-only source (see 'SourceMode'): the rights of
-- the users already forbid it (see 'Auth.pageAccessLevel'), this is the last
-- check
writableSource :: PagesDB -> SourceName -> ExceptT Edit.SaveFailure IO ()
writableSource db source = unless (U.isWritableSource db source) $ throwError $
  Edit.SaveForbidden $ "the source " ++ T.unpack source ++ " is read-only"

-- | Commits by Kiwi these files of a source before their write: their
-- changes made outside of kiwi, if any, and those not tracked yet (see
-- 'Git.commitFiles'), so that they stay in its history. A failure stops the
-- write.
preCommit :: ServerState -> SourceName -> T.Text -> [FilePath] -> ExceptT Edit.SaveFailure IO ()
preCommit ss source message paths =
  liftIO (Git.commitFiles (U.sourceDir (contentDir ss) source) paths "Kiwi" message) >>= \case
    Left e -> do
      liftIO $ logger ss L.Warn $ T.pack $ "files not committed before their write: " ++ e
      throwError $ Edit.SaveFailed $ "the files could not be committed before their write: " ++ e
    Right committed -> liftIO $ forM_ committed $ \f ->
      logger ss L.Info $ T.pack $ "pre-update commit: " ++ f

-- | Commits these files of a source, written by kiwi for a user (author
-- "LOGIN via Kiwi"), with this message (see 'Git.commitFiles'); the commit
-- and its failure are logged
commitAs :: ServerState -> Login -> SourceName -> T.Text -> [FilePath] -> IO ()
commitAs ss login source message paths =
  Git.commitFiles (U.sourceDir (contentDir ss) source) paths (loginUser login <> " via Kiwi") message >>= \case
    Left e -> logger ss L.Warn $ T.pack $ "files not committed: " ++ e
    Right committed -> forM_ committed $ \f -> logger ss L.Info $ T.pack $ "committed: " ++ f

-- | Message of a commit: the line of Kiwi, then the message of the user (if
-- any, its CR removed, at most 2000 characters) after a blank line
commitMessage :: T.Text -> Maybe T.Text -> T.Text
commitMessage line messageM = case T.strip . T.take 2000 . T.filter (/= '\r') <$> messageM of
  Just m | not (T.null m) -> line <> "\n\n" <> m
  _ -> line

-- | Message of the commit of a page: "PREFIX SOURCE:ID (kiwi NAME)",
-- followed by the message of the user, if any (see 'commitMessage')
pageMessage :: ServerState -> T.Text -> PageUID -> Maybe T.Text -> T.Text
pageMessage ss prefix (source, pid) = commitMessage (kiwiLine ss $ T.concat [prefix, source, ":", pid])

-- | The first line of a commit of kiwi: what it does, and the kiwi
-- ("... (kiwi NAME)")
kiwiLine :: ServerState -> T.Text -> T.Text
kiwiLine ss what = T.concat [what, " (kiwi ", kiwiName ss, ")"]

-- | Runs a write under the lock of the reloads, on the pages as they are
-- then: its failure, or its result
underLock :: ServerState -> (PagesDB -> ExceptT Edit.SaveFailure IO a) -> IO (Either Edit.SaveFailure a)
underLock ss write = withMVar (pagesDBLock ss) $ \_ ->
  runExceptT (liftIO (readIORef (pagesDB ss)) >>= write)

-- | A step of a write in IO: its exception is a failure of the server
io :: IO a -> ExceptT Edit.SaveFailure IO a
io = withExceptT (\e -> Edit.SaveFailed $ show (e :: IOException)) . ExceptT . try
