{-# LANGUAGE MultiWayIf #-}

-- | Accounts, passwords, sessions and the session cookie
module Kiwi.Auth
  ( -- * Sessions
    getSessions
  , modifySessions
  , loadSessions
  , requestLogin
  , hashToken
  , newSessionToken
  , newSession
  , parseSessions        -- exported for tests
  , renderSessions       -- exported for tests
  , SessionStatus (..)   -- exported for tests
  , sessionStatus        -- exported for tests
    -- * API tokens
  , tokensFile
  , accountsFile
  , sessionsFile
  , findAccount
  , loadTokens
  , dumpTokens
  , tokenLogin
  , newApiToken
    -- * Cookies
  , setKiwiCookie
  , getKiwiCookie
  , deleteKiwiCookie
  , cookieName           -- exported for tests
    -- * Accounts and passwords
  , checkLogin
  , verifyLogin          -- exported for tests
  , hashPassword
  , isAdmin
  , loginIsAdmin
  , pageAccessLevel
  , accessLevel
  , canCreateIn
  , creatableSources
  , hasArchives
  , readableQuery
  , readableAnyArchiveQuery
  , randomText
  , loadAccounts
  , refusedLinesWarning
  , reloadAccounts
  , reloadAccountsIO
  , dumpAccounts
  , parseAccounts        -- exported for tests
  , renderAccounts       -- exported for tests
  , validateLogin
  , parseGroups
  , ownerWarning         -- exported for tests
    -- * Logs
  , clientAddress
  , sanitizeLogText
  ) where

import           Control.Concurrent.MVar (readMVar, modifyMVar_, withMVar)
import           Control.Concurrent.QSem (QSem, waitQSem, signalQSem)
import           Control.Exception (IOException, bracket_, evaluate, try)
import           Control.Monad (join)
import           Control.Monad.Reader
import qualified Crypto.Error as CE
import           Crypto.Hash (hashWith, SHA256 (..))
import qualified Crypto.KDF.Argon2 as Argon2
import qualified Crypto.Random as CR
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import           Data.Char (isAlphaNum, isAscii, isDigit, isPrint)
import           Data.IORef (readIORef, atomicWriteIORef)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import           Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import qualified System.FilePath as FP
import qualified System.Posix.Files as PF
import           System.Posix.Types (UserID)
import qualified Web.Scotty.Cookie as CK

import qualified Kiwi.Log as Log
import           Kiwi.Meta (sourceMeta)
import           Kiwi.Types
import           Kiwi.Utils (asksK, getFileContent, tshow, askState, askLogin)
import qualified Kiwi.Utils as U
import qualified Utils.DocIndex as DI
import qualified Utils.DocIndex.Restricted as RDI


--------------------------------------------------------------------------------
-- Sessions

getSessions :: ActM Sessions
getSessions = do
  sM <- asksK sessions
  liftIO $ readMVar sM

-- | Modify sessions and save them to disk. The MVar is held during the
-- whole operation, so concurrent modifications (login, logout) are
-- serialized and the file always matches the memory state. Expired
-- sessions are purged at the same time.
modifySessions :: (Sessions -> Sessions) -> ActM ()
modifySessions f = do
  sM <- asksK sessions
  kd <- asksK kiwiDir
  logger' <- asksK logger
  liftIO $ modifyMVar_ sM $ \s -> do
    now <- Time.getCurrentTime
    let newS = M.filter (isSessionValid now) $ f s
    warningM <- dumpSessions newS $ sessionsFile kd
    mapM_ (logger' Log.Warn . T.pack) warningM
    return newS

-- | Maximum duration of a session, server side and for the cookie.
sessionMaxAge :: Time.NominalDiffTime
sessionMaxAge = 365 * Time.nominalDay

-- | A session is valid if it has been opened less than 'sessionMaxAge' ago.
isSessionValid :: Time.UTCTime -> Session -> Bool
isSessionValid now s =
  Time.diffUTCTime now (sessionTime s) < sessionMaxAge

-- | Short fingerprint of the salt of an account, kept in its sessions: the
-- salt changes with the password, and when the account is created again,
-- which closes the sessions opened before
saltFingerprint :: T.Text -> T.Text
saltFingerprint = T.take 16 . hashToken

-- | New session of an account
newSession :: Account -> Time.UTCTime -> Session
newSession a = Session (accountId a) (saltFingerprint $ accountSalt a)

-- | Key of a session in 'Sessions' and in the _sessions file: the hex
-- SHA-256 of the token of the cookie, so that reading the file does not
-- give the tokens. The token is random and long, a fast hash is enough.
hashToken :: T.Text -> T.Text
hashToken = tshow . hashWith SHA256 . TE.encodeUtf8

-- | A new random session token, for the cookie
newSessionToken :: IO T.Text
newSessionToken = randomText 128

-- | What a session gives to a request
data SessionStatus = NoSession              -- ^ unknown or expired session
                   | RevokedSession T.Text  -- ^ valid session of an account that
                                            -- no longer exists, or whose
                                            -- password has changed
                   | ActiveSession Login    -- ^ with the current groups of the account
  deriving (Eq, Show)

sessionStatus :: [Account] -> Time.UTCTime -> Maybe Session -> SessionStatus
sessionStatus accounts' now sessionM = case sessionM of
  Nothing -> NoSession
  Just s
    | not (isSessionValid now s) -> NoSession
    | otherwise -> maybe (RevokedSession $ sessionUser s) ActiveSession $ sessionLogin accounts' s

-- | Login of the request, from the session cookie. The groups are those of
-- the account in memory (read again at each login and reload), and the
-- session of a removed account, or of a changed password, is closed.
requestLogin :: ActM (Maybe Login)
requestLogin = do
  tokenM <- getKiwiCookie
  sess <- getSessions
  let found = do token <- tokenM
                 let key = hashToken token
                 session <- M.lookup key sess
                 return (key, session)
  case found of
    Nothing -> return Nothing
    Just (key, session) -> do
      accounts' <- liftIO . readIORef =<< asksK accounts
      now <- liftIO Time.getCurrentTime
      case sessionStatus accounts' now (Just session) of
        NoSession -> return Nothing
        ActiveSession l -> return (Just l)
        RevokedSession user -> do
          modifySessions (M.delete key)
          deleteKiwiCookie
          logger' <- asksK logger
          liftIO $ logger' Log.Info $
            "session closed, the account no longer exists or its password has changed: " <> user
          return Nothing

-- | Load sessions from file. Expired sessions, and those with an unreadable
-- login time, are dropped.
loadSessions :: FP.FilePath -> IO Sessions
loadSessions p = do
  fcM <- getFileContent p
  td <- Time.getCurrentTime
  return $ M.filter (isSessionValid td) $ maybe M.empty parseSessions fcM

-- | One session per line: token hash:user:salt fingerprint:login time
-- (seconds since the epoch). Lines of former formats (token:user:groups:time)
-- are ignored.
parseSessions :: T.Text -> Sessions
parseSessions = M.fromList . mapMaybe readSession . T.lines
  where
    readSession l = case T.splitOn ":" l of
      [key, user, saltFp, time]
        | isHex 64 key && not (T.null user) && isHex 16 saltFp -> do
            time' <- Time.parseTimeM False Time.defaultTimeLocale "%s" (T.unpack time)
            Just (key, Session user saltFp time')
      _ -> Nothing
    -- as made by 'hashToken': lowercase hex digits
    isHex n k = T.length k == n && T.all (`elem` ("0123456789abcdef" :: String)) k

renderSessions :: Sessions -> T.Text
renderSessions = T.unlines . map renderSession . M.toList
  where renderSession (key, s) =
          T.intercalate ":" [ key, sessionUser s, sessionSaltFp s
                            , T.pack $ Time.formatTime Time.defaultTimeLocale "%s" (sessionTime s) ]

-- | Save sessions to file (see 'parseSessions'), with a warning if its
-- owner had to change (see 'writePrivateFile')
dumpSessions :: Sessions -> FP.FilePath -> IO (Maybe String)
dumpSessions sessions' p = writePrivateFile p $ renderSessions sessions'


--------------------------------------------------------------------------------
-- API tokens

-- | File of the API tokens, next to kiwi.ini: one line by token, in the
-- format of the sessions (see 'parseSessions'): hash of the token, login,
-- fingerprint of the salt of the account, creation time. A token does not
-- expire; it is revoked by its removal, by the removal of its account, or by
-- a new password of its account (new salt), as the sessions.
tokensFile :: FP.FilePath -> FP.FilePath
tokensFile kiwiDir' = FP.combine kiwiDir' "_tokens"

-- | File of the accounts, next to kiwi.ini (see 'loadAccounts')
accountsFile :: FP.FilePath -> FP.FilePath
accountsFile kiwiDir' = FP.combine kiwiDir' "_accounts"

-- | File of the sessions, next to kiwi.ini (see 'parseSessions')
sessionsFile :: FP.FilePath -> FP.FilePath
sessionsFile kiwiDir' = FP.combine kiwiDir' "_sessions"

-- | The account of this login, if any
findAccount :: [Account] -> T.Text -> Maybe Account
findAccount accounts' l = L.find ((== l) . accountId) accounts'

-- | The login that a session or a token gives (see 'Session'): with the
-- current groups of its account, when the account still exists and has the
-- same salt (no new password since)
sessionLogin :: [Account] -> Session -> Maybe Login
sessionLogin accounts' s = do
  a <- findAccount accounts' (sessionUser s)
  if saltFingerprint (accountSalt a) == sessionSaltFp s
    then Just (Login (accountId a) (accountGroups a) (sessionTime s))
    else Nothing

-- | The tokens of the file, none when it does not exist
loadTokens :: FP.FilePath -> IO Sessions
loadTokens p = maybe M.empty parseSessions <$> getFileContent p

-- | Save the tokens to the file, with a warning if its owner had to change
-- (see 'writePrivateFile')
dumpTokens :: Sessions -> FP.FilePath -> IO (Maybe String)
dumpTokens tokens p = writePrivateFile p $ renderSessions tokens

-- | Login given by a token (its hash is the key of the tokens, see
-- 'hashToken'), with the current groups of its account
tokenLogin :: [Account] -> Sessions -> T.Text -> Maybe Login
tokenLogin accounts' tokens token = M.lookup (hashToken token) tokens >>= sessionLogin accounts'

-- | A new API token of an account, with its key in the tokens
newApiToken :: Account -> IO (T.Text, (T.Text, Session))
newApiToken a = do
  token <- randomText 48
  now <- Time.getCurrentTime
  return (token, (hashToken token, newSession a now))


--------------------------------------------------------------------------------
-- Cookies

-- | Name of the session cookie: kiwi-NAME-PORT, with the alphanumeric
-- characters of the name only. Cookies do not depend on the port, so that
-- two kiwis of the same host need different names.
cookieName :: T.Text -> Int -> T.Text
cookieName name port' = T.concat ["kiwi-", T.filter isAlphaNum name, "-", tshow port']

getCookieName :: ActM T.Text
getCookieName = cookieName <$> asksK kiwiName <*> asksK kiwiPort

-- | Session cookie: not readable from javascript (HttpOnly), not sent
-- on cross-site POST requests (SameSite=Lax), valid for the whole site,
-- and only sent over HTTPS if secure-cookie is set in config.
kiwiCookie :: T.Text -> ActM CK.SetCookie
kiwiCookie value = do
  cn <- getCookieName
  secure <- asksK secureCookie
  return $ (CK.makeSimpleCookie cn value)
             { CK.setCookiePath     = Just "/"
             , CK.setCookieHttpOnly = True
             , CK.setCookieSameSite = Just CK.sameSiteLax
             , CK.setCookieSecure   = secure
             }

setKiwiCookie :: T.Text -> ActM ()
setKiwiCookie v = do
  c <- kiwiCookie v
  CK.setCookie $ c { CK.setCookieMaxAge = Just (realToFrac sessionMaxAge) }

getKiwiCookie :: ActM (Maybe T.Text)
getKiwiCookie  = CK.getCookie =<< getCookieName

deleteKiwiCookie :: ActM ()
deleteKiwiCookie = do
  c <- kiwiCookie ""
  CK.setCookie $ c { CK.setCookieMaxAge = Just 0 }


--------------------------------------------------------------------------------
-- Accounts and passwords

-- | The account, if the password is right. A hash is computed even for an
-- unknown login (with a dummy account), so that the response time does not
-- tell whether the account exists. A login or password longer than
-- 'maxCredentialBytes' fails at once, without any hash.
verifyLogin :: [Account] -> T.Text -> T.Text -> Maybe Account
verifyLogin accounts' u p
  | credentialsTooLong u p = Nothing
  | otherwise =
  let accountM = L.find (\acc -> accountId acc == u) accounts'
      a = fromMaybe dummyAccount accountM
      -- evaluated first, whether the account exists or not
      passwordOk = hashPassword (accountSalt a) p == Just (accountHash a)
  in if passwordOk && isJust accountM then accountM else Nothing
  where
    -- no Argon2 hash is made of zeros only
    dummyAccount = Account "" "kiwi-dummy-salt0" (T.replicate 64 "0") []

-- | 'verifyLogin', with at most as many hashes computed at the same time as
-- the semaphore allows (each one takes 19 MiB of memory)
checkLogin :: QSem -> [Account] -> T.Text -> T.Text -> IO (Maybe Account)
checkLogin sem accounts' u p
  | credentialsTooLong u p = return Nothing
  | otherwise =
      bracket_ (waitQSem sem) (signalQSem sem) $ evaluate $ verifyLogin accounts' u p

-- | Maximum size of a login or a password, in UTF-8 bytes
maxCredentialBytes :: Int
maxCredentialBytes = 1024

credentialsTooLong :: T.Text -> T.Text -> Bool
credentialsTooLong u p = any ((> maxCredentialBytes) . BS.length . TE.encodeUtf8) [u, p]

-- | hex encoded Argon2id hash of password, with given salt
-- (fails if salt is shorter than 8 bytes)
hashPassword :: T.Text -> T.Text -> Maybe T.Text
hashPassword salt pass =
  let hashM = Argon2.hash argon2Options (TE.encodeUtf8 pass) (TE.encodeUtf8 salt) 32
  in TE.decodeUtf8 . B16.encode <$> CE.maybeCryptoError hashM
  where
    -- OWASP recommended parameters: 19 MiB, 2 iterations, 1 thread
    argon2Options = Argon2.Options { Argon2.iterations = 2
                                   , Argon2.memory = 19 * 1024
                                   , Argon2.parallelism = 1
                                   , Argon2.variant = Argon2.Argon2id
                                   , Argon2.version = Argon2.Version13 }

-- | Whether the user of the request is an admin
isAdmin :: ActM Bool
isAdmin = loginIsAdmin <$> askLogin

-- | Whether the user is logged in, and in the "admin" group
loginIsAdmin :: Maybe Login -> Bool
loginIsAdmin = maybe False (elem "admin" . loginGroups)

-- | The groups that give the user their rights: "public" (everyone), and
-- those of their account once logged in
readerGroups :: Maybe Login -> [T.Text]
readerGroups loginM = "public" : maybe [] loginGroups loginM

-- | Right of the user on the page, if any: the highest one of their groups
-- in the access of the page ("public" for everyone), every right for
-- admins; the read right at most in a read-only source (see 'SourceMode')
pageAccessLevel :: PagesDB -> Maybe Login -> Page -> Maybe AccessLevel
pageAccessLevel db loginM p = cap <$> accessLevel loginM (pageAccess p)
  where cap | U.isWritableSource db (fst $ pageUID p) = id
            | otherwise = min AccessRead

-- | Right of the user on a page of this access (see 'pageAccessLevel')
accessLevel :: Maybe Login -> Access -> Maybe AccessLevel
accessLevel loginM access
  | loginIsAdmin loginM = Just AccessAdmin
  | otherwise = case [ l | (g, l) <- access, g `elem` readerGroups loginM ] of
      [] -> Nothing
      ls -> Just (maximum ls)

-- | The pages the user can read, archived or not: "public" ones for anonymous
-- users, those of their groups too once logged in, all of them for admins
readableQuery :: Maybe Login -> Bool -> DI.Query MetaField DocIndexKey
readableQuery loginM archive =
  DI.And [readableAnyArchiveQuery loginM, U.qOnly FieldArchive archive]

-- | The pages the user can read (see 'readableQuery'), archived ones included
readableAnyArchiveQuery :: Maybe Login -> DI.Query MetaField DocIndexKey
readableAnyArchiveQuery loginM
  -- every page is in the archive field
  | loginIsAdmin loginM = U.qHasField FieldArchive
  | otherwise = U.qAny FieldAccess (readerGroups loginM)


-- | Random alphanumeric text of length l, from a cryptographically
-- secure generator (used for session keys and password salts).
randomText :: Int -> IO T.Text
randomText l = go l T.empty
 where
   go n acc
     | n <= 0 = return acc
     | otherwise = do
         bytes <- CR.getRandomBytes (n + 8) :: IO BS.ByteString
         -- rejection sampling: keep only bytes below 248 (4 * 62), so that
         -- every character has the same probability
         let chars = T.pack $ map toChar $ filter (< limit) $ BS.unpack bytes
             new = T.take n chars
         go (n - T.length new) (acc <> new)
   limit = fromIntegral (4 * length alphaNum)
   toChar w = alphaNum !! (fromIntegral w `mod` length alphaNum)
   alphaNum = ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9']


-- | The accounts of the file, and the numbers of its lines that are refused
-- (see 'parseAccounts'). No account without file.
loadAccounts :: FP.FilePath -> IO ([Account], [Int])
loadAccounts p = maybe ([], []) parseAccounts <$> getFileContent p

-- | Message for the refused lines of the accounts file, if any. The lines
-- are not shown: they may hold a password hash.
refusedLinesWarning :: FP.FilePath -> [Int] -> Maybe String
refusedLinesWarning _ [] = Nothing
refusedLinesWarning p ns = Just $ concat
  [ "accounts file ", p, ": line", if length ns > 1 then "s " else " "
  , L.intercalate ", " (map show ns), " ignored, an account line is "
  , "1:login:salt:hash:groups" ]

-- | Read the accounts file again into the server state (at each login and
-- reload). Reloads are serialized, so that an older read can not replace a
-- newer one. On a read error, the accounts are kept as they are, and the
-- error is logged.
reloadAccounts :: ActM ()
reloadAccounts = askState >>= liftIO . reloadAccountsIO

-- | 'reloadAccounts', out of a request (see 'Kiwi.Server.reloadKiwi')
reloadAccountsIO :: ServerState -> IO ()
reloadAccountsIO ss = do
  let accR = accounts ss
      lock = accountsLock ss
      logger' = logger ss
      p = accountsFile (kiwiDir ss)
  withMVar lock $ \_ -> do
    r <- try $ loadAccounts p
    case r of
      Right (accs, refused) -> do
        atomicWriteIORef accR accs
        mapM_ (logger' Log.Warn . T.pack) $ refusedLinesWarning p refused
      Left e -> logger' Log.Error $ T.pack $
                "unable to read " ++ p ++ ", the accounts are kept as they were: "
                ++ show (e :: IOException)

-- | One account per line. A line starts with the version of its format,
-- which gives the function reading the rest of the line: these functions
-- are never modified, a new format is a new version with its own function.
-- The other lines are refused, and their numbers (from 1) are returned;
-- blank lines are ignored.
parseAccounts :: T.Text -> ([Account], [Int])
parseAccounts t =
  let results = [ (n, readAccount l) | (n, l) <- zip [1 ..] (T.lines t)
                                     , not (T.null $ T.strip l) ]
  in ([ acc | (_, Just acc) <- results ], [ n | (n, Nothing) <- results ])
  where
    readAccount l = case T.splitOn ":" l of
      "1" : fields -> decodeAccountV1 fields
      _ -> Nothing

-- | Version 1 of an account line, after its version:
-- login:salt:hash:groups (comma separated), with the password hashed by
-- 'hashPassword'. NEVER MODIFY this function: add a version instead.
decodeAccountV1 :: [T.Text] -> Maybe Account
decodeAccountV1 fields = case fields of
  [lg, salt, hash, grps] | not (T.null lg) -> Just $
    Account lg salt hash (filter (not . T.null) $ T.splitOn "," grps)
  _ -> Nothing

-- | The accounts, as lines of the latest version (see 'parseAccounts')
renderAccounts :: [Account] -> T.Text
renderAccounts = T.unlines . map renderAccount
  where renderAccount a = T.intercalate ":" [ "1", accountId a, accountSalt a, accountHash a,
                                              T.intercalate "," $ accountGroups a ]

-- | Save accounts to file, with a warning if its owner had to change (see
-- 'writePrivateFile')
dumpAccounts :: [Account] -> FP.FilePath -> IO (Maybe String)
dumpAccounts accounts' p = writePrivateFile p $ renderAccounts accounts'

-- | A login is made of ASCII letters, digits, '-' and '_'
validateLogin :: T.Text -> Either String T.Text
validateLogin l
  | T.null l = Left "the login can not be empty"
  | T.all allowed l = Right l
  | otherwise = Left "invalid login, only letters, digits, '-' and '_' are allowed"
  where allowed c = isAscii c && (isAlphaNum c || c == '-' || c == '_')

-- | Comma separated groups, at least one, without ':' (the separator of the
-- accounts file)
parseGroups :: T.Text -> Either String [T.Text]
parseGroups t =
  let groups = map T.strip $ T.splitOn "," t
  in if | all T.null groups -> Left "at least one group is needed"
        | any T.null groups -> Left "a group name can not be empty"
        | any (T.any (== ':')) groups -> Left "a group name can not contain ':'"
        | any (T.any (not . isPrint)) groups -> Left "a group name can not contain control characters"
        | otherwise -> Right groups


-- | Write a file atomically (see 'U.atomicWrite'), only readable by its
-- owner: the temporary file has the mode 0600. The new file keeps the owner
-- and group of the former one when possible (kiwi access run with sudo);
-- otherwise, if its owner changes, a warning is returned.
writePrivateFile :: FP.FilePath -> T.Text -> IO (Maybe String)
writePrivateFile p content = do
  oldOwnerM <- either (\e -> const Nothing (e :: IOException))
                      (\st -> Just (PF.fileOwner st, PF.fileGroup st))
               <$> try (PF.getFileStatus p)
  U.atomicWrite p (\tmp -> join <$> traverse (keepOwner tmp) oldOwnerM) (TE.encodeUtf8 content)
  where
    keepOwner tmp (u, g) = do
      st <- PF.getFileStatus tmp
      if (PF.fileOwner st, PF.fileGroup st) == (u, g) then return Nothing
      else do
        r <- try $ PF.setOwnerAndGroup tmp u g
        return $ case r of
          Right () -> Nothing
          Left e -> const (ownerWarning p u (PF.fileOwner st)) (e :: IOException)

-- | Warning when the owner of a file changes from the first user id to the
-- second one
ownerWarning :: FP.FilePath -> UserID -> UserID -> Maybe String
ownerWarning p old new
  | old == new = Nothing
  | otherwise = Just $ concat
      [ "warning: the owner of ", p, " changes from user id ", show old, " to "
      , show new, ", a kiwi server running as user id ", show old
      , " may no longer be able to read it" ]


--------------------------------------------------------------------------------
-- Logs

-- | Address of the client, without the port, from the show of the WAI
-- remote host ("1.2.3.4:5678", "[::1]:5678"). Kiwi trusts no proxy, so
-- X-Forwarded-For is not read.
clientAddress :: String -> T.Text
clientAddress s =
  let t = T.pack s
      (hostColon, port') = T.breakOnEnd ":" t
  in if not (T.null hostColon) && not (T.null port') && T.all isDigit port'
     then T.dropEnd 1 hostColon
     else t

-- | Text given by the client, safe to write in a log line: without control
-- or other non printable characters (no forged lines), and not too long
sanitizeLogText :: T.Text -> T.Text
sanitizeLogText = T.take 100 . T.filter isPrint


-- | Whether the user can read archived pages
hasArchives :: Maybe Login -> PagesDB -> Bool
hasArchives loginM db = not $ S.null $ RDI.queryIdSet (pagesIndex db) (readableQuery loginM True)

-- | The sources where the user can create a page (see 'canCreateIn')
creatableSources :: PagesDB -> Maybe Login -> [SourceName]
creatableSources db loginM = filter (canCreateIn db loginM) (M.keys $ dbSources db)

-- | Whether the user can create a page in this source: when kiwi writes in
-- the source (see 'SourceMode'), and a page without header would get there
-- an access (default of the config and of the source) that gives the user
-- the write right; every source where kiwi writes for the admins (see
-- 'Kiwi.Write.createPage', which checks the access of the page created)
canCreateIn :: PagesDB -> Maybe Login -> SourceName -> Bool
canCreateIn db loginM source =
  U.isWritableSource db source &&
  accessLevel loginM (fromMaybe [] $ metaAccess $ sourceMeta scM (defaultMeta db))
    >= Just AccessWrite
  where scM = sourceConfig (sourcesConfig db) source
