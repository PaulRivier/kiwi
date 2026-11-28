module Kiwi.EditSpec (editSpec) where

import           Control.Monad (forM_)
import           Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.List as L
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

import           Kiwi.Edit
import           Kiwi.Types
import qualified Kiwi.Write as Write
import           TestUtils

editSpec :: Spec
editSpec = do
  let file = "title: T\nuid: x\nprevious-uids: old\ntags: a\naccess: fam:w, public\n\
             \archive: no\n\nHello"

  let -- the hashes of the header and of the body of a file
      hashes t = let (h, b) = splitFile t in (textHash h, textHash b)
      saveBy level meta b = let (mh, bh) = hashes file
                            in editorChange mh bh meta b level [] (TE.encodeUtf8 file, file)

  it "hides the access to the editors with the write right, and the uid to all" $ do
    editorMeta [] AccessWrite file `shouldBe` Right "title: T\ntags: a\narchive: no\n"
    editorMeta [] AccessAdmin file `shouldBe` Right "title: T\ntags: a\naccess: fam:w, public\narchive: no\n"
    -- without metadata
    editorMeta [] AccessWrite "\n\nHello" `shouldBe` Right ""

  it "keeps the access of the file when the write right saves, and the uid" $ do
    saveBy AccessWrite "title: New\naccess: public\narchive: yes" "Bye"
      `shouldBe` Right ("title: New\nuid: x\nprevious-uids: old\naccess: fam:w, public\n\
                        \archive: yes\n\nBye\n", ["access"])
    saveBy AccessAdmin "title: New\naccess: public" "Bye"
      `shouldBe` Right ("title: New\nuid: x\nprevious-uids: old\naccess: public\n\nBye\n", [])
    saveBy AccessAdmin "title: New\nuid: y\nprevious-uids:" "Bye"
      `shouldBe` Right ("title: New\nuid: x\nprevious-uids: old\n\nBye\n", ["previous-uids", "uid"])
    saveBy AccessWrite "not a header" "Bye"
      `shouldBe` Left (SaveInvalid "invalid metadata header, line 1")
    -- the header and the body must both be those read
    let (mh, bh) = hashes file
        change m b = editorChange m b "title: New" "Bye" AccessWrite [] (TE.encodeUtf8 file, file)
    change "0000" bh `shouldBe` Left SaveConflict
    change mh "0000" `shouldBe` Left SaveConflict

  it "splits a file into its header and body as written, and joins them back" $ do
    splitFile "title: T\nuid: x\n\n# A\n\n\nB\n" `shouldBe` ("title: T\nuid: x", "# A\n\n\nB\n")
    -- a header alone, or a body alone
    splitFile "title: T\n" `shouldBe` ("title: T", "")
    splitFile "\n\nHello\n" `shouldBe` ("", "Hello\n")
    uncurry joinFile (splitFile file) `shouldBe` file
    joinFile "title: T" "" `shouldBe` "title: T\n\n"

  it "reads a header sent apart from its body: no blank line inside" $ do
    metaText "\n\ntitle: T\ntags: a\n\n \n" `shouldBe` Right "title: T\ntags: a"
    metaText "title: T\n\ntags: a\n" `shouldSatisfy` either (const True) (const False)
    let hashOf = textHash . fst . splitFile
        change level h sent = metaChange h sent level [] (TE.encodeUtf8 file, file)
    -- the body as written, the protected keys kept
    change AccessWrite (hashOf file) "title: New\naccess: public\n"
      `shouldBe` Right ("title: New\nuid: x\nprevious-uids: old\naccess: fam:w, public\n\nHello", ["access"])
    change AccessWrite "0000" "title: New\n" `shouldBe` Left SaveConflict
    bodyText (textHash "Hello") "Bye" AccessWrite [] (TE.encodeUtf8 file, file)
      `shouldBe` Right ("title: T\nuid: x\nprevious-uids: old\ntags: a\naccess: fam:w, public\n\
                        \archive: no\n\nBye\n", ())
    bodyText (textHash "Bye") "Bye" AccessWrite [] (TE.encodeUtf8 file, file) `shouldBe` Left SaveConflict

  it "edits lines by their numbers in the version read, in one pass" $ do
    let six = "1\n2\n3\n4\n5\n6\n"
        linesOf = fmap (T.lines . fst)
        failsWith m r = either (m `L.isInfixOf`) (const False) r
    -- the numbers are those of the version read, whatever the order
    applyLineEdits [ReplaceLines 2 3 "a", InsertAfter 5 "x\ny"] six
      `shouldBe` Right ("1\na\n4\n5\nx\ny\n6\n", [LineResult (2, 2) (2, 3), LineResult (5, 6) (5, 5)])
    linesOf (applyLineEdits [InsertAfter 5 "x\ny", ReplaceLines 2 3 "a"] six)
      `shouldBe` Right ["1", "a", "4", "5", "x", "y", "6"]
    -- a deletion: an empty new passage, between two lines
    applyLineEdits [ReplaceLines 1 2 ""] six `shouldBe` Right ("3\n4\n5\n6\n", [LineResult (1, 0) (1, 2)])
    -- at the start and at the end
    applyLineEdits [InsertAfter 0 "a", InsertAfter 6 "z"] six
      `shouldBe` Right ("a\n1\n2\n3\n4\n5\n6\nz\n", [LineResult (1, 1) (0, 0), LineResult (8, 8) (6, 6)])
    -- at the same place, in the order of the list; around a replacement
    linesOf (applyLineEdits [ReplaceLines 2 3 "r", InsertAfter 1 "i", InsertAfter 3 "j"] six)
      `shouldBe` Right ["1", "r", "i", "j", "4", "5", "6"]
    linesOf (applyLineEdits [InsertAfter 1 "i", ReplaceLines 2 3 "r"] six)
      `shouldBe` Right ["1", "i", "r", "4", "5", "6"]
    -- moves, down and up
    applyLineEdits [MoveAfter 1 2 4] six `shouldBe` Right ("3\n4\n1\n2\n5\n6\n", [LineResult (3, 4) (1, 2)])
    linesOf (applyLineEdits [MoveAfter 5 6 0, ReplaceLines 3 3 "c"] six)
      `shouldBe` Right ["5", "6", "1", "2", "c", "4"]
    -- a text without line end at its end, a new text without line end
    applyLineEdits [ReplaceLines 2 2 "x"] "a\nb" `shouldBe` Right ("a\nx\n", [LineResult (2, 2) (2, 2)])
    applyLineEdits [InsertAfter 0 "x"] "" `shouldBe` Right ("x\n", [LineResult (1, 1) (0, 0)])
    -- refused: lines out of the text, overlaps, an insertion between two
    -- deleted lines, a move that does not move, an empty insertion
    applyLineEdits [ReplaceLines 0 1 "x"] six `shouldSatisfy` failsWith "edit 1: the lines 0-1 are not lines"
    applyLineEdits [ReplaceLines 3 2 "x"] six `shouldSatisfy` failsWith "edit 1: the lines 3-2"
    applyLineEdits [InsertAfter 1 "x", InsertAfter 7 "x"] six `shouldSatisfy` failsWith "edit 2: no line 7"
    applyLineEdits [ReplaceLines 2 4 "", MoveAfter 4 5 0] six
      `shouldSatisfy` failsWith "edit 2: its lines 4-5 overlap those of edit 1 (2-4)"
    applyLineEdits [ReplaceLines 2 4 "x", InsertAfter 3 "y"] six
      `shouldSatisfy` failsWith "edit 2: it inserts after line 3, between the lines 2-4 of edit 1"
    applyLineEdits [MoveAfter 2 3 1] six `shouldSatisfy` failsWith "would not move"
    applyLineEdits [MoveAfter 2 3 3] six `shouldSatisfy` failsWith "would not move"
    applyLineEdits [InsertAfter 2 ""] six `shouldSatisfy` failsWith "the new text is empty"
    -- with the hash of the body read, the header kept
    linesChange (textHash "Hello") [InsertAfter 1 "World"] AccessWrite [] (TE.encodeUtf8 file, file)
      `shouldBe` Right ( "title: T\nuid: x\nprevious-uids: old\ntags: a\naccess: fam:w, public\n\
                         \archive: no\n\nHello\nWorld\n", [LineResult (2, 2) (1, 1)] )
    linesChange "0000" [InsertAfter 1 "World"] AccessWrite [] (TE.encodeUtf8 file, file) `shouldBe` Left SaveConflict

  it "checks a page to save: same file, valid text" $ do
    let db = mkPagesDB [mkPage ("src", "other") [] [] False 1, mkPage ("src", "x") [] [] False 1]
        bytes = TE.encodeUtf8 file
        (mh, bh) = hashes file
        check m meta' = checkSave "/k/content" db AccessAdmin (editorChange m bh meta' "Bye")
                          "/k/content/src/p.md" (bytes, file)
    check mh "title: New"
      `shouldBe` Right ("title: New\nuid: x\nprevious-uids: old\n\nBye\n", [])
    check "0000" "title: New" `shouldBe` Left SaveConflict
    check mh "not a header" `shouldBe` Left (SaveInvalid "invalid metadata header, line 1")

  -- requests to a kiwi with accounts: ann (admin), bob (family), joe (friends)
  let pages = [ ("p.md", "title: Page\nuid: p\naccess: family:w, friends, public\n\n\
                        \Hello\n\nWorld")
              , ("q.md", "uid: q\ntitle: Other\naccess: family:w\n\nQ")
              , ("secret.md", "uid: secret\ntitle: Secret\naccess: nobody\n\nS") ]
      onKiwi test = withKiwiState [ ("ann", "secret", ["admin"]), ("bob", "secret", ["family"])
                                  , ("joe", "secret", ["friends"]) ] pages $
                      \cd _ app -> WT.runSession (test cd) app
      request method headers path form = WT.srequest $ WT.SRequest
        (WT.setPath Wai.defaultRequest
           { Wai.requestMethod = method
           , Wai.requestHeaders = ("Content-Type", "application/x-www-form-urlencoded") : headers }
           path)
        form
      get path = request "GET" [] path ""
      post path params = request "POST" [] path (encode params)
      encode params = BL.fromStrict $ URI.renderSimpleQuery False
        [ (BC.pack k, TE.encodeUtf8 v) | (k, v) <- params ]
      login user = post "/login" [("username", user), ("password", "secret")]
      body = TL.toStrict . TLE.decodeUtf8 . WT.simpleBody
      status = Net.statusCode . WT.simpleStatus
      pagePath cd name = cd FP.</> "s" FP.</> name
      -- the git repository of the source s
      repoOf cd = cd FP.</> "s"
      hashOf cd name = fileHash <$> liftIO (BS.readFile $ pagePath cd name)
      -- the hashes of the header and of the body of a page file, for the editor
      hashesOf cd name = hashes . TE.decodeUtf8 <$> liftIO (BS.readFile $ pagePath cd name)
      -- the fields of the editor of a text "header, blank line, body"
      pageFields text = let (m, b) = splitFile text in [("meta", m), ("body", b)]
      save (mh, bh) text = post "/save-page" $
        [("source", "s"), ("id", "p"), ("meta-hash", mh), ("body-hash", bh)] ++ pageFields text

  it "gives the editor to the users with the write right" $ onKiwi $ \_ -> do
    anonymous <- get "/edit/s/p"
    liftIO $ status anonymous `shouldBe` 401
    _ <- login "joe"
    reader <- get "/edit/s/p"
    liftIO $ status reader `shouldBe` 403
    _ <- login "bob"
    editor <- get "/edit/s/p?line=3"
    liftIO $ status editor `shouldBe` 200
    -- the header and the body in two text areas
    liftIO $ body editor `shouldSatisfy` T.isInfixOf "name=\"meta\" class=\"editor-meta\""
    liftIO $ body editor `shouldSatisfy` T.isInfixOf "\ntitle: Page\n</textarea>"
    liftIO $ body editor `shouldSatisfy` T.isInfixOf "name=\"body\" class=\"editor-text\" rows=\"30\">\nHello\n\nWorld</textarea>"
    -- the line of the body
    liftIO $ body editor `shouldSatisfy` T.isInfixOf "data-line=\"3\""
    liftIO $ body editor `shouldSatisfy` (not . T.isInfixOf "access:")
    liftIO $ lookup "Cache-Control" (WT.simpleHeaders editor) `shouldBe` Just "no-store"
    liftIO $ body editor `shouldSatisfy` T.isInfixOf "name=\"message\""
    -- a page that bob can not read is not found
    secret <- get "/edit/s/secret"
    liftIO $ status secret `shouldBe` 404
    _ <- login "ann"
    admin <- get "/edit/s/p"
    liftIO $ body admin `shouldSatisfy` T.isInfixOf "access: family:w, friends, public"

  it "gives the vocabulary of the pages of the source that the user can read" $
    -- bob can create a page in s
    withKiwiConfig ["[source s]", "access: family:w"]
      [("ann", "secret", ["admin"]), ("bob", "secret", ["family"])]
      [ ("p.md", "title: P\nuid: p\ntags: cuisine > pâtes\nzone: nord, x</script>\n\
                 \access: family:w, public\n\nP")
      , ("old.md", "title: Old\nuid: old\ntags: vieux, œufs\narchive: yes\naccess: family\n\nO")
      , ("secret.md", "title: S\nuid: secret\ntags: caché\nzone: secrète\naccess: nobody\n\nS")
      , ("../t/o.md", "title: O\nuid: o\ntags: ailleurs\naccess: public\n\nO") ] $
      \_ _ app -> flip WT.runSession app $ do
        _ <- login "bob"
        editor <- body <$> get "/edit/s/p"
        let has t = liftIO $ editor `shouldSatisfy` T.isInfixOf t
            hasNot t = liftIO $ editor `shouldSatisfy` (not . T.isInfixOf t)
        has "<script type=\"application/json\" id=\"meta-vocabulary\">"
        -- the text of a value that no page has, for app.js
        has "data-new-value=\"new value\""
        -- the tags and their prefixes, archives included, "œ" sorted as "oe"
        has "\"values\":[\"cuisine\",\"cuisine > pâtes\",\"œufs\",\"vieux\"]"
        -- the custom fields, with their description; no "<" in the script
        has "\"description\":\"the area\",\"key\":\"zone\",\"values\":[\"nord\",\"x\\u003c/script>\"]"
        has "\"key\":\"archive\",\"values\":[\"no\",\"yes\"]"
        has "\"auto/french\""
        has "\"key\":\"title\",\"values\":[]"
        -- not the pages that bob can not read, nor those of other sources,
        -- nor the access, without the admin right, nor the uids
        mapM_ hasNot ["caché", "secrète", "ailleurs", "\"key\":\"access\"", "\"key\":\"uid\"", "x</script>"]
        newPage <- body <$> get "/new/s"
        liftIO $ newPage `shouldSatisfy` T.isInfixOf "\"cuisine > pâtes\""
        liftIO $ newPage `shouldSatisfy` (not . T.isInfixOf "\"key\":\"access\"")
        _ <- login "ann"
        admin <- body <$> get "/edit/s/p"
        liftIO $ admin `shouldSatisfy`
          T.isInfixOf "\"key\":\"access\",\"rights\":[\"r\",\"w\",\"a\"],\"values\":[\"family\",\"nobody\",\"public\"]"
        liftIO $ admin `shouldSatisfy` T.isInfixOf "\"caché\""
        adminNew <- body <$> get "/new/s"
        liftIO $ adminNew `shouldSatisfy` T.isInfixOf "\"key\":\"access\""

  it "shows the edition links to the users with the write right" $ onKiwi $ \_ -> do
    anonymous <- body <$> get "/page/s/p"
    liftIO $ anonymous `shouldSatisfy` (not . T.isInfixOf "/edit/s/p")
    liftIO $ anonymous `shouldSatisfy` T.isInfixOf "<p data-line=\"1\">Hello</p>"
    _ <- login "bob"
    editor <- body <$> get "/page/s/p"
    liftIO $ editor `shouldSatisfy` T.isInfixOf "href=\"/edit/s/p\" class=\"icon edit-page\""
    liftIO $ editor `shouldSatisfy` T.isInfixOf "data-edit-url=\"/edit/s/p\""

  it "saves a page, with the admin metadata of its file, and reloads it" $ onKiwi $ \cd -> do
    _ <- login "bob"
    h <- hashesOf cd "p.md"
    saved <- save h "title: New\naccess: public\n\nBye"
    liftIO $ status saved `shouldBe` 200
    liftIO $ body saved `shouldBe` "/page/s/p"
    liftIO $ lookup "Kiwi-Ignored-Keys" (WT.simpleHeaders saved) `shouldBe` Just "access"
    content <- liftIO $ BS.readFile $ pagePath cd "p.md"
    liftIO $ content `shouldBe` "title: New\nuid: p\naccess: family:w, friends, public\n\nBye\n"
    page <- body <$> get "/page/s/p"
    liftIO $ page `shouldSatisfy` T.isInfixOf "Bye"
    -- the file has changed since the hash was read
    conflict <- save h "title: Again\n\nBye"
    liftIO $ status conflict `shouldBe` 409
    h' <- hashesOf cd "p.md"
    invalid <- save h' "not a header\n\nBye"
    liftIO $ status invalid `shouldBe` 400
    liftIO $ body invalid `shouldBe` "invalid metadata header, line 1"

  it "keeps the uid of the page, even when an admin sends another one" $ onKiwi $ \cd -> do
    _ <- login "ann"
    h <- hashesOf cd "p.md"
    moved <- save h "title: Page\nuid: q\naccess: public\n\nHello"
    liftIO $ status moved `shouldBe` 200
    liftIO $ body moved `shouldBe` "/page/s/p"
    liftIO $ lookup "Kiwi-Ignored-Keys" (WT.simpleHeaders moved) `shouldBe` Just "uid"
    content <- liftIO $ BS.readFile $ pagePath cd "p.md"
    liftIO $ content `shouldBe` "title: Page\nuid: p\naccess: public\n\nHello\n"

  it "saves the text sent with windows line endings" $ onKiwi $ \cd -> do
    _ <- login "ann"
    (mh, bh) <- hashesOf cd "p.md"
    saved <- post "/save-page" [ ("source", "s"), ("id", "p"), ("meta-hash", mh), ("body-hash", bh)
                               , ("meta", "title: Page\r\naccess: public\r\n"), ("body", "Hello\r\nAgain") ]
    liftIO $ status saved `shouldBe` 200
    content <- liftIO $ BS.readFile $ pagePath cd "p.md"
    liftIO $ content `shouldBe` "title: Page\nuid: p\naccess: public\n\nHello\nAgain\n"

  it "refuses the edition requests from other sites" $ onKiwi $ \cd -> do
    _ <- login "bob"
    (mh, bh) <- hashesOf cd "p.md"
    let params = encode $ [("source", "s"), ("id", "p"), ("meta-hash", mh), ("body-hash", bh)]
                          ++ pageFields "title: X\n\nX"
    other <- request "POST" [("Origin", "https://evil.example"), ("Host", "kiwi.example")]
                     "/save-page" params
    liftIO $ status other `shouldBe` 403
    same <- request "POST" [("Origin", "https://kiwi.example"), ("Host", "kiwi.example")]
                    "/save-page" params
    liftIO $ status same `shouldBe` 200

  let onRepo kiwiLines test = withGit $
        withKiwiConfig kiwiLines [("bob", "secret", ["family"])] pages $ \cd _ app -> do
          git (repoOf cd) ["add", "."]
          git (repoOf cd) ["commit", "-q", "-m", "init"]
          WT.runSession (test cd) app

  it "checks the right of the account itself, under the lock (Write.updatePage)" $ withGit $
    withKiwiState [] pages $ \cd ss _ -> do
      now <- Time.getCurrentTime
      written <- T.pack <$> readFile (cd FP.</> "s" FP.</> "p.md")
      let change = bodyText (textHash $ snd $ splitFile written) "Bye"
          update who = Write.updatePage ss (Login who ["friends"] now) Nothing
      update "joe" ("s", "p") change
        `shouldReturn` Left (SaveForbidden "the account can not write this page")
      update "joe" ("s", "gone") change `shouldReturn` Left SaveConflict
      saved <- Write.updatePage ss (Login "bob" ["family"] now) Nothing ("s", "p") change
      fmap fst saved `shouldBe` Right "title: Page\nuid: p\naccess: family:w, friends, public\n\nBye\n"

  it "commits a saved page in its git repository" $ onRepo [] $ \cd -> do
    _ <- login "bob"
    h <- hashesOf cd "p.md"
    saved <- save h "title: New\n\nBye"
    liftIO $ status saved `shouldBe` 200
    liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%an <%ae>|%cn <%ce>|%s"]
      `shouldReturn` "bob via Kiwi <>|Kiwi <>|Edit s:p (kiwi kiwi)\n"
    -- no pre-update commit: the file was not changed outside of kiwi
    liftIO $ gitOut (repoOf cd) ["rev-list", "--count", "HEAD"] `shouldReturn` "2\n"
    liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""

  let logOf cd n = gitOut (repoOf cd) ["log", "-" ++ show (n :: Int), "--format=%an <%ae>|%cn <%ce>|%s"]
      saveCommits = "bob via Kiwi <>|Kiwi <>|Edit s:p (kiwi kiwi)\n\
                    \Kiwi <>|Kiwi <>|Pre-update commit of s:p (kiwi kiwi)\n"

  it "first commits the changes made outside of kiwi, as Kiwi" $ onRepo [] $ \cd -> do
    _ <- login "bob"
    liftIO $ appendFile (pagePath cd "p.md") "\n\nOutside"
    outside <- liftIO $ readFile (pagePath cd "p.md")
    h <- hashesOf cd "p.md"
    saved <- save h "title: New\n\nBye"
    liftIO $ status saved `shouldBe` 200
    liftIO $ logOf cd 3 `shouldReturn` (saveCommits ++ "test <test@test>|test <test@test>|init\n")
    liftIO $ gitOut (repoOf cd) ["show", "HEAD~1:p.md"] `shouldReturn` outside
    liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""

  it "first commits a page file that is not tracked yet, as Kiwi" $ onRepo [] $ \cd -> do
    _ <- login "bob"
    liftIO $ git (repoOf cd) ["rm", "-q", "--cached", "p.md"]
    liftIO $ git (repoOf cd) ["commit", "-q", "-m", "untrack"]
    h <- hashesOf cd "p.md"
    saved <- save h "title: New\n\nBye"
    liftIO $ status saved `shouldBe` 200
    liftIO $ logOf cd 2 `shouldReturn` saveCommits

  it "adds the message of the editor to the commit" $ onRepo [] $ \cd -> do
    _ <- login "bob"
    (mh, bh) <- hashesOf cd "p.md"
    saved <- post "/save-page" $ [ ("source", "s"), ("id", "p"), ("meta-hash", mh), ("body-hash", bh)
                                 , ("message", "Typo fixed") ] ++ pageFields "title: New\n\nBye"
    liftIO $ status saved `shouldBe` 200
    liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%B"]
      `shouldReturn` "Edit s:p (kiwi kiwi)\n\nTypo fixed\n\n"
    -- an empty message adds nothing
    (mh', bh') <- hashesOf cd "p.md"
    again <- post "/save-page" $ [ ("source", "s"), ("id", "p"), ("meta-hash", mh'), ("body-hash", bh')
                                 , ("message", " ") ] ++ pageFields "title: New\n\nBye again"
    liftIO $ status again `shouldBe` 200
    liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%B"] `shouldReturn` "Edit s:p (kiwi kiwi)\n\n"

  it "writes nothing in a read-only source" $
    onRepo ["[source s]", "read-only: yes"] $ \cd -> do
      _ <- login "bob"
      page <- body <$> get "/page/s/p"
      liftIO $ page `shouldSatisfy` (not . T.isInfixOf "/edit/s/p")
      editor <- get "/edit/s/p"
      liftIO $ status editor `shouldBe` 403
      h <- hashesOf cd "p.md"
      saved <- save h "title: New\n\nBye"
      liftIO $ status saved `shouldBe` 403
      creation <- get "/new/s"
      liftIO $ status creation `shouldBe` 403
      liftIO $ gitOut (repoOf cd) ["rev-list", "--count", "HEAD"] `shouldReturn` "1\n"
      liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""

  it "writes nothing in a source that is not the top of a git repository" $
    withKiwiConfig [] [("ann", "secret", ["admin"]), ("bob", "secret", ["family"])] pages $ \cd _ app -> do
      D.removeDirectoryRecursive (repoOf cd FP.</> ".git")
      flip WT.runSession app $ do
        -- the mode of the sources is read at each load
        _ <- login "bob"
        h <- hashesOf cd "p.md"
        unclassified <- save h "title: New\n\nBye"
        liftIO $ status unclassified `shouldBe` 500
        _ <- login "ann"
        reloaded <- post "/reload" []
        liftIO $ status reloaded `shouldBe` 200
        _ <- login "bob"
        refused <- save h "title: New\n\nBye"
        liftIO $ status refused `shouldBe` 403
        content <- liftIO $ readFile (pagePath cd "p.md")
        liftIO $ content `shouldSatisfy` (not . L.isInfixOf "Bye")

  it "previews the content of a text, relative to its page" $ onKiwi $ \_ -> do
    _ <- login "bob"
    preview <- post "/preview" [ ("source", "s"), ("id", "p")
                               , ("body", "*Hi* [o](page:q) [x](<page: none>)") ]
    liftIO $ status preview `shouldBe` 200
    liftIO $ body preview `shouldSatisfy` T.isInfixOf "<em>Hi</em>"
    liftIO $ body preview `shouldSatisfy`
      T.isInfixOf "<a href=\"/page/s/none\" class=\"kiwi-link-page kiwi-link-broken\">x</a>"
    -- the body only: a header in it is text
    asText <- post "/preview" [("source", "s"), ("id", "p"), ("body", "title: T")]
    liftIO $ body asText `shouldSatisfy` T.isInfixOf "title: T"

  -- creation of pages: bob (family) can write in the source s
  let sourceLines = ["[source s]", "access: family:w, public"]
      onNewKiwi test = withKiwiConfig sourceLines
                         [ ("ann", "secret", ["admin"]), ("bob", "secret", ["family"])
                         , ("joe", "secret", ["friends"]) ] pages $
                         \cd _ app -> WT.runSession (test cd) app
      create params = post "/create-page" (("source", "s") : params)
      -- the uid of the page of an URL /page/s/UID
      uidOf = T.drop (T.length "/page/s/")

  it "gives the form of a new page to the users who can write in the source" $ onNewKiwi $ \_ -> do
    anonymous <- get "/new/s"
    liftIO $ status anonymous `shouldBe` 401
    anonymousSources <- get "/new"
    liftIO $ status anonymousSources `shouldBe` 401
    _ <- login "joe"
    reader <- get "/new/s"
    liftIO $ status reader `shouldBe` 403
    readerPage <- body <$> get "/page/s/p"
    liftIO $ readerPage `shouldSatisfy` (not . T.isInfixOf "new-page")
    _ <- login "bob"
    form <- get "/new/s"
    liftIO $ status form `shouldBe` 200
    liftIO $ body form `shouldSatisfy` T.isInfixOf "action=\"/create-page\""
    liftIO $ body form `shouldSatisfy` T.isInfixOf "\ntitle: </textarea>"
    liftIO $ body form `shouldSatisfy` (not . T.isInfixOf "name=\"folder\"")
    unknown <- get "/new/none"
    liftIO $ status unknown `shouldBe` 404
    sources <- get "/new"
    liftIO $ body sources `shouldSatisfy` T.isInfixOf "href=\"/new/s\""
    -- the button of the navigation bar goes to the form of the source of the page
    page <- body <$> get "/page/s/p"
    liftIO $ page `shouldSatisfy` T.isInfixOf "href=\"/new/s\" class=\"icon new-page\""
    _ <- login "ann"
    adminForm <- get "/new/s"
    liftIO $ body adminForm `shouldSatisfy` T.isInfixOf "name=\"folder\""
    liftIO $ body adminForm `shouldSatisfy` T.isInfixOf "class=\"page-folder-auto\""
    liftIO $ body adminForm `shouldSatisfy` T.isInfixOf "id=\"page-folders\">[]</script>"

  it "creates a page named after its title, and reloads the pages" $ onNewKiwi $ \cd -> do
    _ <- login "bob"
    -- no similar page: INBOX
    created <- create (pageFields "title: Hello world\n\nBody")
    liftIO $ status created `shouldBe` 200
    let url = body created
    liftIO $ url `shouldSatisfy` T.isPrefixOf "/page/s/"
    content <- liftIO $ BS.readFile $ pagePath cd ("INBOX" FP.</> "Hello world.md")
    liftIO $ content `shouldBe` TE.encodeUtf8 ("title: Hello world\nuid: " <> uidOf url <> "\n\nBody\n")
    page <- get (TE.encodeUtf8 url)
    liftIO $ status page `shouldBe` 200
    liftIO $ body page `shouldSatisfy` T.isInfixOf "Body"
    -- a title is needed
    untitled <- create (pageFields "tags: a\n\nBody")
    liftIO $ status untitled `shouldBe` 400
    blank <- create (pageFields "title:  \n\nBody")
    liftIO $ status blank `shouldBe` 400
    -- only the admins choose the folder and the name
    withFolder <- create (pageFields "title: T\n\nBody" ++ [("folder", "sub")])
    liftIO $ status withFolder `shouldBe` 403
    withName <- create (pageFields "title: T\n\nBody" ++ [("folder", ""), ("name", "t")])
    liftIO $ status withName `shouldBe` 403
    _ <- login "joe"
    reader <- create (pageFields "title: T\n\nBody")
    liftIO $ status reader `shouldBe` 403
    _ <- login "ann"
    admin <- create (pageFields "title: T\n\nBody" ++ [("folder", " /sub/deep/ "), ("name", "t.md")])
    liftIO $ status admin `shouldBe` 200
    adminContent <- liftIO $ BS.readFile $ pagePath cd ("sub" FP.</> "deep" FP.</> "t.md")
    liftIO $ adminContent `shouldBe` TE.encodeUtf8 ("title: T\nuid: " <> uidOf (body admin) <> "\n\nBody\n")
    -- empty: INBOX and the title
    inbox <- create (pageFields "title: T\n\nBody" ++ [("folder", ""), ("name", "")])
    liftIO $ status inbox `shouldBe` 200
    inboxFile <- liftIO $ D.doesFileExist $ pagePath cd ("INBOX" FP.</> "T.md")
    liftIO $ inboxFile `shouldBe` True
    invalid <- create (pageFields "title: T\n\nBody" ++ [("folder", "a/../b")])
    liftIO $ status invalid `shouldBe` 400
    slash <- create (pageFields "title: T\n\nBody" ++ [("name", "a/b")])
    liftIO $ status slash `shouldBe` 400

  it "refuses the creation requests from other sites" $ onNewKiwi $ \_ -> do
    _ <- login "bob"
    other <- request "POST" [("Origin", "https://evil.example"), ("Host", "kiwi.example")]
                     "/create-page" (encode $ ("source", "s") : pageFields "title: X\n\nX")
    liftIO $ status other `shouldBe` 403

  it "previews the content of a new page, in its source" $ onNewKiwi $ \_ -> do
    _ <- login "bob"
    preview <- post "/preview" [ ("source", "s"), ("id", "")
                               , ("body", "[o](page:q) [x](<page: none>)") ]
    liftIO $ status preview `shouldBe` 200
    liftIO $ body preview `shouldSatisfy`
      T.isInfixOf "<a href=\"/page/s/none\" class=\"kiwi-link-page kiwi-link-broken\">x</a>"
    _ <- login "joe"
    reader <- post "/preview" [("source", "s"), ("id", ""), ("body", "x")]
    liftIO $ status reader `shouldBe` 403

  it "commits a created page, with the message of the form" $ withGit $
    withKiwiConfig sourceLines [("bob", "secret", ["family"])] pages $ \cd _ app -> do
      git (repoOf cd) ["add", "."]
      git (repoOf cd) ["commit", "-q", "-m", "init"]
      flip WT.runSession app $ do
        _ <- login "bob"
        created <- create (pageFields "title: New\n\nBody" ++ [("message", "From the web")])
        liftIO $ status created `shouldBe` 200
        liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%an|%B"] `shouldReturn`
          T.unpack ("bob via Kiwi|Create s:" <> uidOf (body created) <> " (kiwi kiwi)\n\nFrom the web\n\n")
        liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""

  -- deletion of pages: carl has the admin right on the pages d and e, bob the
  -- write right; d links two files, pic only by it, doc also by e
  let delPages = [ ("d.md", "title: Doomed\nuid: d\naccess: family:w, editors:a, public\n\n\
                            \![p](file:ABCDEFGH12) [doc](file:ABCDEFGH13)")
                 , ("e.md", "title: Linking\nuid: e\naccess: editors:a, public\n\n\
                            \[d](page:d) [doc](file:ABCDEFGH13)")
                 , ("pic__ABCDEFGH12.png", "png")
                 , ("doc__ABCDEFGH13.txt", "doc") ]
      delAccounts = [ ("ann", "secret", ["admin"]), ("bob", "secret", ["family"])
                    , ("carl", "secret", ["editors"]) ]
      onDelKiwi kiwiLines test = withGit $
        withKiwiConfig kiwiLines delAccounts delPages $ \cd _ app -> do
          git (repoOf cd) ["add", "."]
          git (repoOf cd) ["commit", "-q", "-m", "init"]
          WT.runSession (test cd) app
      deletion h params = post "/delete-page" ([("source", "s"), ("id", "d"), ("hash", h)] ++ params)
      exists cd name = liftIO $ D.doesFileExist (pagePath cd name)

  it "asks the users with the admin right on a page to confirm its deletion" $
    onDelKiwi [] $ \_ -> do
      anonymous <- get "/delete/s/d"
      liftIO $ status anonymous `shouldBe` 401
      _ <- login "bob"
      writer <- get "/delete/s/d"
      liftIO $ status writer `shouldBe` 403
      writerEditor <- body <$> get "/edit/s/d"
      liftIO $ writerEditor `shouldSatisfy` (not . T.isInfixOf "/delete/s/d")
      _ <- login "carl"
      editor <- body <$> get "/edit/s/d"
      liftIO $ editor `shouldSatisfy` T.isInfixOf "href=\"/delete/s/d\""
      confirm <- get "/delete/s/d"
      liftIO $ status confirm `shouldBe` 200
      let page = body confirm
      -- the page linking to it, the file only it links (by its name), the box
      liftIO $ page `shouldSatisfy` T.isInfixOf "href=\"/page/s/e\">Linking</a>"
      liftIO $ page `shouldSatisfy` T.isInfixOf "<code>pic.png</code>"
      liftIO $ page `shouldSatisfy` (not . T.isInfixOf "doc.txt")
      liftIO $ page `shouldSatisfy` T.isInfixOf "name=\"delete-files\""
      liftIO $ page `shouldSatisfy` T.isInfixOf "value=\"ABCDEFGH12\""
      liftIO $ page `shouldSatisfy` T.isInfixOf "action=\"/delete-page\""
      -- the paths for the admins only
      liftIO $ page `shouldSatisfy` (not . T.isInfixOf "s/d.md")
      _ <- login "ann"
      adminPage <- body <$> get "/delete/s/d"
      liftIO $ adminPage `shouldSatisfy` T.isInfixOf "<code>s/d.md</code>"
      liftIO $ adminPage `shouldSatisfy` T.isInfixOf "<code>pic__ABCDEFGH12.png</code>"

  it "deletes a page and the files only it links, in git, then goes home" $
    onDelKiwi [] $ \cd -> do
      _ <- login "carl"
      liftIO $ appendFile (pagePath cd "d.md") "\n\nOutside"
      h <- hashOf cd "d.md"
      deleted <- deletion h [ ("message", "Obsolete"), ("delete-files", "yes")
                            , ("file", "ABCDEFGH12") ]
      liftIO $ status deleted `shouldBe` 303
      liftIO $ lookup "Location" (WT.simpleHeaders deleted) `shouldBe` Just "/"
      exists cd "d.md" >>= liftIO . (`shouldBe` False)
      exists cd "pic__ABCDEFGH12.png" >>= liftIO . (`shouldBe` False)
      exists cd "doc__ABCDEFGH13.txt" >>= liftIO . (`shouldBe` True)
      liftIO $ gitOut (repoOf cd) ["log", "-2", "--format=%an|%B"] `shouldReturn`
        "carl via Kiwi|Delete s:d Doomed (kiwi kiwi)\n\nObsolete\n\n\
        \Files deleted:\n- pic__ABCDEFGH12.png\n\n\
        \Kiwi|Pre-delete commit of s:d (kiwi kiwi)\n\n"
      -- the change made outside of kiwi is in the history
      liftIO $ gitOut (repoOf cd) ["show", "HEAD~1:d.md"] >>= (`shouldSatisfy` ("Outside" `L.isInfixOf`))
      liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""
      gone <- get "/page/s/d"
      liftIO $ status gone `shouldBe` 404

  it "keeps the files of a deleted page unless asked" $ onDelKiwi [] $ \cd -> do
    _ <- login "carl"
    h <- hashOf cd "d.md"
    deleted <- deletion h [("file", "ABCDEFGH12")]
    liftIO $ status deleted `shouldBe` 303
    exists cd "pic__ABCDEFGH12.png" >>= liftIO . (`shouldBe` True)
    liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%B"] `shouldReturn` "Delete s:d Doomed (kiwi kiwi)\n\n"

  it "refuses a deletion when the page or its files changed" $ onDelKiwi [] $ \cd -> do
    _ <- login "carl"
    conflict <- deletion "0000" []
    liftIO $ status conflict `shouldBe` 409
    liftIO $ body conflict `shouldSatisfy` T.isInfixOf "check again what will be deleted"
    -- the confirmation again, with the hash of the file
    h <- hashOf cd "d.md"
    liftIO $ body conflict `shouldSatisfy` T.isInfixOf ("value=\"" <> h <> "\"")
    -- a file that another page links
    linked <- deletion h [("delete-files", "yes"), ("file", "ABCDEFGH13")]
    liftIO $ status linked `shouldBe` 409
    exists cd "d.md" >>= liftIO . (`shouldBe` True)
    exists cd "doc__ABCDEFGH13.txt" >>= liftIO . (`shouldBe` True)
    other <- request "POST" [("Origin", "https://evil.example"), ("Host", "kiwi.example")]
                     "/delete-page" (encode [("source", "s"), ("id", "d"), ("hash", h)])
    liftIO $ status other `shouldBe` 403
    _ <- login "bob"
    writer <- deletion h []
    liftIO $ status writer `shouldBe` 403
    exists cd "d.md" >>= liftIO . (`shouldBe` True)

  it "deletes no page of a read-only source" $
    onDelKiwi ["[source s]", "read-only: yes"] $ \cd -> do
      _ <- login "carl"
      editor <- get "/edit/s/d"
      liftIO $ status editor `shouldBe` 403
      confirm <- get "/delete/s/d"
      liftIO $ status confirm `shouldBe` 403
      h <- hashOf cd "d.md"
      refused <- deletion h []
      liftIO $ status refused `shouldBe` 403
      exists cd "d.md" >>= liftIO . (`shouldBe` True)

  it "deletes nothing when a file is ignored by git" $ onDelKiwi [] $ \cd -> do
    liftIO $ writeFile (repoOf cd FP.</> ".gitignore") "*.png\n"
    liftIO $ git (repoOf cd) ["rm", "-q", "--cached", "pic__ABCDEFGH12.png"]
    liftIO $ git (repoOf cd) ["add", ".gitignore"]
    liftIO $ git (repoOf cd) ["commit", "-q", "-m", "ignore"]
    _ <- login "carl"
    h <- hashOf cd "d.md"
    -- the commit before the deletion fails
    refused <- deletion h [("delete-files", "yes"), ("file", "ABCDEFGH12")]
    liftIO $ status refused `shouldBe` 500
    exists cd "d.md" >>= liftIO . (`shouldBe` True)
    exists cd "pic__ABCDEFGH12.png" >>= liftIO . (`shouldBe` True)

  -- the files sent by the editor: ann (admin), bob (family: write right on
  -- p and on sub/r), joe (friends: read right on p)
  let filePages = pages ++ [("sub/r.md", "uid: r\ntitle: R\naccess: family:w\n\nR")]
      onFiles kiwiLines test = withGit $
        withKiwiConfig kiwiLines [ ("ann", "secret", ["admin"]), ("bob", "secret", ["family"])
                                 , ("joe", "secret", ["friends"]) ] filePages $ \cd _ app -> do
          git (repoOf cd) ["add", "."]
          git (repoOf cd) ["commit", "-q", "-m", "init"]
          WT.runSession (test cd) app
      sendFile headers path bytes = WT.srequest $ WT.SRequest
        (WT.setPath Wai.defaultRequest
           { Wai.requestMethod = "POST"
           , Wai.requestHeaders = ("Content-Type", "application/octet-stream") : headers }
           path)
        bytes
      -- the uid of the answer of a file sent
      sentUid r = T.take 10 $ snd $ T.breakOnEnd "\"uid\":\"" (body r)
      -- the files of a folder of the source, without the pages
      filesIn cd dir = filter (\f -> not (".md" `L.isSuffixOf` f || "." `L.isPrefixOf` f)) . L.sort <$>
                         liftIO (D.listDirectory (repoOf cd FP.</> dir))

  it "adds the files sent by the editor of a page next to the page, with a uid" $
    onFiles [] $ \cd -> do
      _ <- login "bob"
      sent <- sendFile [] "/new-file/s?page=p&name=sch%C3%A9ma.png" "PNG"
      let uid = sentUid sent
      liftIO $ do
        status sent `shouldBe` 200
        T.length uid `shouldBe` 10
        body sent `shouldSatisfy` T.isInfixOf "\"name\":\"schéma.png\""
        body sent `shouldSatisfy` T.isInfixOf ("\"link\":\"![schéma.png](file:" <> uid <> ")\"")
      let name = "sch\xe9ma__" ++ T.unpack uid ++ ".png"
      liftIO $ BS.readFile (repoOf cd FP.</> name) `shouldReturn` "PNG"
      liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%an <%ae>|%cn <%ce>|%s"]
        `shouldReturn` ("bob via Kiwi <>|Kiwi <>|Add file s:" ++ T.unpack uid ++
                        " sch\xe9ma.png (kiwi kiwi)\n")
      liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""
      -- served once a page links it
      unlinked <- get ("/file/s/" <> TE.encodeUtf8 uid)
      liftIO $ status unlinked `shouldBe` 404
      h <- hashesOf cd "p.md"
      saved <- save h ("title: Page\n\n![s](file:" <> uid <> ")")
      liftIO $ status saved `shouldBe` 200
      linkedFile <- get ("/file/s/" <> TE.encodeUtf8 uid)
      liftIO $ status linkedFile `shouldBe` 200
      liftIO $ WT.simpleBody linkedFile `shouldBe` "PNG"
      -- the editor lists the files that the page links, with their link
      editor <- get "/edit/s/p"
      liftIO $ body editor `shouldSatisfy` T.isInfixOf
        ("<li data-uid=\"" <> sentUid sent <> "\" data-link=\"![schéma.png](file:" <> sentUid sent
         <> ")\"><span class=\"file-name\">schéma.png</span>")
      -- none in the form of a new page (only admins create pages in s)
      _ <- login "ann"
      newForm <- get "/new/s"
      liftIO $ body newForm `shouldSatisfy` T.isInfixOf "<ul class=\"editor-files-list\"></ul>"
      -- the same name again: another file; a file that is not an image
      again <- sendFile [] "/new-file/s?page=p&name=sch%C3%A9ma.png" "PNG2"
      liftIO $ sentUid again `shouldNotBe` uid
      notes <- sendFile [] "/new-file/s?page=r&name=%20notes.txt%20" "notes"
      liftIO $ body notes `shouldSatisfy`
        T.isInfixOf ("\"link\":\"[notes.txt](file:" <> sentUid notes <> ")\"")
      -- next to the page in its folder
      filesIn cd "sub" >>= liftIO . (`shouldBe` ["notes__" ++ T.unpack (sentUid notes) ++ ".txt"])
      liftIO $ length <$> filesIn cd "." `shouldReturn` 3  -- the two images, sub

  it "adds the files of the form of a new page to INBOX" $
    onFiles [] $ \cd -> do
      _ <- login "bob"
      refused <- sendFile [] "/new-file/s?name=a.pdf" "PDF"
      liftIO $ status refused `shouldBe` 403
      _ <- login "ann"
      sent <- sendFile [] "/new-file/s?page=&name=a.pdf" "PDF"
      liftIO $ status sent `shouldBe` 200
      filesIn cd "." >>= liftIO . (`shouldBe` ["INBOX", "sub"])
      filesIn cd "INBOX" >>= liftIO . (`shouldBe` ["a__" ++ T.unpack (sentUid sent) ++ ".pdf"])

  it "refuses the files without the right, a page name, too large, from other sites" $
    onFiles ["max-upload-size: 1"] $ \cd -> do
      let send = sendFile [] "/new-file/s?page=p&name=x.png"
      anonymous <- send "X"
      liftIO $ status anonymous `shouldBe` 401
      _ <- login "joe"
      reader <- send "X"
      liftIO $ status reader `shouldBe` 403
      _ <- login "bob"
      forM_ ["x.md", "", "a/b.png", "_x.png", ".x", "x.png~", "x.bak"] $ \n -> do
        r <- sendFile [] ("/new-file/s?page=p&name=" <> URI.urlEncode True n) "X"
        liftIO $ (n, status r) `shouldBe` (n, 400)
      unnamed <- sendFile [] "/new-file/s?page=p" "X"
      liftIO $ status unnamed `shouldBe` 400
      missing <- sendFile [] "/new-file/s?page=none&name=x.png" "X"
      liftIO $ status missing `shouldBe` 404
      large <- send (BL.replicate (1024 * 1024 + 1) 0)
      liftIO $ status large `shouldBe` 413
      declared <- sendFile [("Content-Length", "2000000")] "/new-file/s?page=p&name=x.png" "X"
      liftIO $ status declared `shouldBe` 413
      other <- sendFile [("Origin", "https://evil.example"), ("Host", "kiwi.example")]
                        "/new-file/s?page=p&name=x.png" "X"
      liftIO $ status other `shouldBe` 403
      -- no file left, not even a temporary one
      filesIn cd "." >>= liftIO . (`shouldBe` ["sub"])
      exact <- send (BL.replicate (1024 * 1024) 0)
      liftIO $ status exact `shouldBe` 200

  it "adds no file to a read-only source" $
    onFiles ["[source s]", "read-only: yes"] $ \cd -> do
      _ <- login "ann"
      r <- sendFile [] "/new-file/s?page=p&name=x.png" "X"
      liftIO $ status r `shouldBe` 403
      n <- sendFile [] "/new-file/s?name=x.png" "X"
      liftIO $ status n `shouldBe` 403
      filesIn cd "." >>= liftIO . (`shouldBe` ["sub"])

  it "deletes a file sent by the editor that no page links" $ onFiles [] $ \cd -> do
    _ <- login "bob"
    sent <- sendFile [] "/new-file/s?page=p&name=x.txt" "X"
    let uid = sentUid sent
        deleteSent page = sendFile [] ("/delete-file/s/" <> TE.encodeUtf8 uid <> page) ""
    _ <- login "joe"
    reader <- deleteSent "?page=p"
    liftIO $ status reader `shouldBe` 403
    _ <- login "bob"
    other <- sendFile [("Origin", "https://evil.example"), ("Host", "kiwi.example")]
                      ("/delete-file/s/" <> TE.encodeUtf8 uid <> "?page=p") ""
    liftIO $ status other `shouldBe` 403
    deleted <- deleteSent "?page=p"
    liftIO $ status deleted `shouldBe` 200
    filesIn cd "." >>= liftIO . (`shouldBe` ["sub"])
    liftIO $ gitOut (repoOf cd) ["log", "-1", "--format=%an <%ae>|%s"]
      `shouldReturn` ("bob via Kiwi <>|Delete file s:" ++ T.unpack uid ++ " x.txt (kiwi kiwi)\n")
    liftIO $ gitOut (repoOf cd) ["status", "--porcelain"] `shouldReturn` ""
    gone <- deleteSent "?page=p"
    liftIO $ status gone `shouldBe` 409
    -- a file that a page links
    linked <- sendFile [] "/new-file/s?page=p&name=y.txt" "Y"
    h <- hashesOf cd "p.md"
    _ <- save h ("title: Page\n\n[y](file:" <> sentUid linked <> ")")
    refused <- sendFile [] ("/delete-file/s/" <> TE.encodeUtf8 (sentUid linked) <> "?page=p") ""
    liftIO $ status refused `shouldBe` 409
    filesIn cd "." >>= liftIO . (`shouldBe` ["sub", "y__" ++ T.unpack (sentUid linked) ++ ".txt"])

  -- the folder of a new page: the vote of the similar pages of the source,
  -- but those at its top, in INBOX and archived
  let filedPages =
        [ (d FP.</> (n ++ ".md"), "title: " ++ n ++ "\nuid: " ++ n ++ "\ntags: " ++ t ++ extra ++ "\n\nTexte\n")
        | (d, t, extra, prefix, count) <-
            [ ("cuisine/desserts", "cuisine > desserts", "", "d", 8 :: Int)
            , ("cuisine/plats", "cuisine > plats", "", "p", 4)
            , ("sport", "sport", "", "s", 10)
            , (".", "cuisine > plats", "", "t", 30)
            , ("INBOX", "cuisine > plats", "", "i", 30)
            , ("vieux", "cuisine > plats", "\narchive: yes", "a", 30) ]
        , i <- [1 .. count], let n = prefix ++ show i ]
      onFiledKiwi lines' test = withKiwiConfig (["[source s]", "access: family:w, public"] ++ lines')
                                  [("ann", "secret", ["admin"]), ("bob", "secret", ["family"])]
                                  filedPages $ \cd _ app -> WT.runSession (test cd) app
      suggest meta = post "/suggest-path" [("source", "s"), ("meta", meta), ("body", "x")]

  it "files a new page in the folder of the similar pages" $ onFiledKiwi [] $ \cd -> do
    _ <- login "bob"
    created <- create (pageFields "title: Tarte\ntags: cuisine > desserts\n\nUne tarte")
    liftIO $ status created `shouldBe` 200
    tarte <- liftIO $ D.doesFileExist $ pagePath cd ("cuisine" FP.</> "desserts" FP.</> "Tarte.md")
    liftIO $ tarte `shouldBe` True
    -- the folder that kiwi would choose: the admins only
    refused <- suggest "title: Match\ntags: sport"
    liftIO $ status refused `shouldBe` 403
    _ <- login "ann"
    match <- suggest "title: Match\ntags: sport"
    liftIO $ (status match, body match) `shouldBe` (200, "sport")
    nothing <- suggest "title: Rien"
    liftIO $ body nothing `shouldBe` "INBOX"
    invalid <- suggest "title: X\n\nzone: x"
    liftIO $ status invalid `shouldBe` 400
    form <- body <$> get "/new/s"
    liftIO $ form `shouldSatisfy` T.isInfixOf "\"cuisine\",\"cuisine/desserts\",\"cuisine/plats\""
    liftIO $ form `shouldSatisfy` T.isInfixOf "class=\"page-folder-auto\""

  it "files every new page in INBOX with new-page-auto-location: no" $
   onFiledKiwi ["new-page-auto-location: no"] $ \cd -> do
    _ <- login "bob"
    created <- create (pageFields "title: Tarte\ntags: cuisine > desserts\n\nUne tarte")
    liftIO $ status created `shouldBe` 200
    tarte <- liftIO $ D.doesFileExist $ pagePath cd ("INBOX" FP.</> "Tarte.md")
    liftIO $ tarte `shouldBe` True
    _ <- login "ann"
    form <- body <$> get "/new/s"
    liftIO $ form `shouldSatisfy` (not . T.isInfixOf "page-folder-auto")
    auto <- suggest "title: Tarte\ntags: cuisine > desserts"
    liftIO $ body auto `shouldBe` "INBOX"

  it "moves the files of the form of a new page from INBOX into its folder, when it links them" $
   onFiledKiwi [] $ \cd -> do
    _ <- login "bob"
    linked <- sendFile [] "/new-file/s?name=photo.png" "PNG"
    unlinked <- sendFile [] "/new-file/s?name=autre.png" "PNG"
    let photo = "photo__" ++ T.unpack (sentUid linked) ++ ".png"
    created <- create (pageFields $ "title: Tarte\ntags: cuisine > desserts\n\nUne tarte\n\n![photo](file:"
                                     <> sentUid linked <> ")")
    liftIO $ status created `shouldBe` 200
    filesIn cd ("cuisine" FP.</> "desserts") >>= liftIO . (`shouldBe` [photo])
    filesIn cd "INBOX" >>= liftIO . (`shouldBe` ["autre__" ++ T.unpack (sentUid unlinked) ++ ".png"])
    served <- get (TE.encodeUtf8 $ "/file/s/" <> sentUid linked)
    liftIO $ status served `shouldBe` 200
    -- one commit: the page, the file gone from the top, the file in the folder
    changed <- liftIO $ gitOut (repoOf cd) ["show", "--name-status", "--no-renames", "--format=", "HEAD"]
    liftIO $ L.sort (lines changed) `shouldBe`
      L.sort [ "A\tcuisine/desserts/Tarte.md", "A\tcuisine/desserts/" ++ photo, "D\tINBOX/" ++ photo ]
    -- a page that goes to INBOX: its files stay there
    note <- sendFile [] "/new-file/s?name=note.txt" "N"
    inbox <- create (pageFields $ "title: Rien\n\n[note](file:" <> sentUid note <> ")")
    liftIO $ status inbox `shouldBe` 200
    filesIn cd "INBOX" >>= liftIO . (`shouldBe` L.sort [ "autre__" ++ T.unpack (sentUid unlinked) ++ ".png"
                                                       , "note__" ++ T.unpack (sentUid note) ++ ".txt" ])

  it "creates the page of an admin at the top of the source with the folder /" $
   onFiledKiwi [] $ \cd -> do
    _ <- login "ann"
    sent <- sendFile [] "/new-file/s?name=plan.pdf" "PDF"
    top <- create (pageFields ("title: Haut\n\n[plan](file:" <> sentUid sent <> ")") ++ [("folder", " / ")])
    liftIO $ status top `shouldBe` 200
    atTop <- liftIO $ D.doesFileExist $ pagePath cd "Haut.md"
    liftIO $ atTop `shouldBe` True
    -- its files follow it
    filesIn cd "." >>= liftIO . (`shouldSatisfy` elem ("plan__" ++ T.unpack (sentUid sent) ++ ".pdf"))
    filesIn cd "INBOX" >>= liftIO . (`shouldSatisfy` (not . any ("plan__" `L.isPrefixOf`)))
    -- "//" too; a folder of slashes alone is the top
    slashes <- create (pageFields "title: Haut\n\nTexte" ++ [("folder", "//")])
    liftIO $ status slashes `shouldBe` 200
    second <- liftIO $ D.doesFileExist $ pagePath cd "Haut (2).md"
    liftIO $ second `shouldBe` True
