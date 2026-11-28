-- | URLs of the pages, and the navigation context in their query string
module Kiwi.Url
  ( pageUrl
  , pageUIDUrl
  , editUrl
  , newPageUrl
  , deleteUrl
  , urlEncodeText
  , urlDecodeText
  , contextParams
  , withoutContextParams
  , inContext
  , searchUrl
  , renderParams
  , pageRefText
  , parsePageRef
  ) where

import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Types.URI as URI

import           Kiwi.Types


-- | A page as SOURCE/UID (answers of the API, commit messages)
pageRefText :: PageUID -> T.Text
pageRefText (s, u) = s <> "/" <> u

-- | A page written SOURCE/UID (spaces around ignored): a source and a uid,
-- neither of them empty; a source name has no "/", a uid neither
parsePageRef :: T.Text -> Maybe PageUID
parsePageRef ref = case T.breakOn "/" (T.strip ref) of
  (s, u) | not (T.null s), Just uid <- T.stripPrefix "/" u, not (T.null uid), not ("/" `T.isInfixOf` uid)
           -> Just (s, uid)
  _ -> Nothing

pageUrl :: Page -> T.Text
pageUrl = pageUIDUrl . pageUID

-- | URL of a page, from its source and id, each one encoded
pageUIDUrl :: PageUID -> T.Text
pageUIDUrl (s, i) = T.concat ["/page/", urlEncodeText s, "/", urlEncodeText i]

-- | URL of the editor of a page (see 'pageUIDUrl')
editUrl :: PageUID -> T.Text
editUrl (s, i) = T.concat ["/edit/", urlEncodeText s, "/", urlEncodeText i]

-- | URL of the confirmation of the deletion of a page (see 'pageUIDUrl')
deleteUrl :: PageUID -> T.Text
deleteUrl (s, i) = T.concat ["/delete/", urlEncodeText s, "/", urlEncodeText i]

-- | URL of the form of a new page in this source
newPageUrl :: T.Text -> T.Text
newPageUrl s = "/new/" <> urlEncodeText s

-- | Query parameters of the navigation context: "source" for each source,
-- as on the browse page, and "archive=yes" in the archives
contextParams :: Context -> [(T.Text, T.Text)]
contextParams ctx = [ ("source", s) | s <- S.toList (contextSources ctx) ]
                    ++ [ ("archive", "yes") | contextArchive ctx ]

-- | The query parameters that are not those of the navigation context (see
-- 'contextParams'): the parameters of the page itself
withoutContextParams :: [(T.Text, T.Text)] -> [(T.Text, T.Text)]
withoutContextParams = filter ((`notElem` ["source", "archive"]) . fst)

-- | Add the navigation context to an URL without query string, before the
-- fragment if any
inContext :: Context -> T.Text -> T.Text
inContext ctx url = let (path, fragment) = T.breakOn "#" url
                    in T.concat [path, renderParams (contextParams ctx), fragment]

-- | URL of the search of the query, in the navigation context
searchUrl :: Context -> T.Text -> T.Text
searchUrl ctx query = "/search" <> renderParams (("query", query) : contextParams ctx)

-- | Query string of the parameters, empty without parameter
renderParams :: [(T.Text, T.Text)] -> T.Text
renderParams ps = TE.decodeUtf8 $ URI.renderQuery True
  [ (TE.encodeUtf8 n, Just $ TE.encodeUtf8 v) | (n, v) <- ps ]

-- | Encodes a path segment: every character but the letters, digits, and
-- "-_.~:@&=+$," ('/', '?', '#', '%' and spaces are encoded)
urlEncodeText :: T.Text -> T.Text
urlEncodeText = TE.decodeUtf8 . URI.urlEncode False . TE.encodeUtf8

-- | Decodes the percent-encoded characters ("%20"); a '%' that does not start
-- one is kept as is ("100%")
urlDecodeText :: T.Text -> T.Text
urlDecodeText = TE.decodeUtf8Lenient . URI.urlDecode False . TE.encodeUtf8
