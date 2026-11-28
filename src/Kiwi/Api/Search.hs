-- | Full-text search of the API, apart from the one of the web pages (see
-- 'Kiwi.Search.searchPages'): same index, same words and stems, but other
-- rules, made for an agent. The pages that contain one of the terms, in the
-- order of the score of the engine (the more terms, the better); each page
-- tells which terms it contains,
-- and where (title, tags, content), and gives a few passages of its text with
-- their line and section. A query can hold exact phrases ("first aid") and
-- excluded words (-baby).
module Kiwi.Api.Search
  ( Query (..)
  , parseQuery
  , Hit (..)
  , hasPhrase
  , Passage (..)
  , passages
  , Found (..)
  , findHits
  , SearchAnswer (..)
  , searchText
  ) where

import           Data.Char (isSpace)
import           Data.Containers.ListUtils (nubOrd)
import           Data.List (isInfixOf, sortOn)
import           Data.Maybe (fromMaybe)
import           Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Text as T

import qualified Kiwi.Api.Text as AT
import           Kiwi.Search (alg, explainPages, extractTerms, termFields, wordsTerms)
import           Kiwi.Types
import           Kiwi.Utils (tshow, countText)
import qualified Utils.DocIndex.Restricted as RDI


-- | A query: its words (those of its phrases included), its exact phrases
-- (between double quotes) and its excluded words (after a "-")
data Query = Query { queryWords :: [T.Text]
                   , queryPhrases :: [T.Text]
                   , queryExcluded :: [T.Text] }
  deriving (Eq, Show)

-- | Query of a text: a quote opens a phrase until the next quote (or the
-- end), a word starting with "-" is excluded
parseQuery :: T.Text -> Query
parseQuery = go (Query [] [] [])
  where
    go q t
      | T.null t' = q { queryWords = reverse (queryWords q)
                      , queryPhrases = reverse (queryPhrases q)
                      , queryExcluded = reverse (queryExcluded q) }
      | Just rest <- T.stripPrefix "\"" t' =
          let (phrase, after) = T.breakOn "\"" rest
              ws = T.words phrase
          in go q { queryWords = reverse ws ++ queryWords q
                  , queryPhrases = [ T.unwords ws | not (null ws) ] ++ queryPhrases q }
                (T.drop 1 after)
      | otherwise =
          let (w, after) = T.break (\c -> isSpace c || c == '"') t'
          in case T.stripPrefix "-" w of
               Just ex | not (T.null ex) -> go q { queryExcluded = ex : queryExcluded q } after
               _ -> go q { queryWords = w : queryWords q } after
      where t' = T.stripStart t

-- | A page found: its score, the terms of the query it contains, and the
-- fields that contain them
data Hit = Hit { hitPage :: Page
               , hitScore :: Float
               , hitTerms :: [T.Text]
               , hitFields :: [PageField] }

-- | Whether the title, the summary or the content of a page has the phrase:
-- its terms follow one another
hasPhrase :: Page -> T.Text -> Bool
hasPhrase p phrase =
  let terms t = concat $ wordsTerms (alg $ pageLang p) (T.words t)
      ts = terms phrase
  in not (null ts) && any ((ts `isInfixOf`) . terms)
                           (pageTitle p : maybe id (:) (pageSummary p) [pagePlainText p])


-- | A line of a page that contains terms of the query: its number in the
-- text of the page, the title of its section (if any), and the words around
-- the first term
data Passage = Passage { passageLine :: Int
                       , passageSection :: Maybe T.Text
                       , passageText :: T.Text }
  deriving (Eq, Show)

-- | At most 'maxPassages' lines of the content of a page that contain some of
-- the terms (by stem, in the lang of the page), given its content (lines
-- counted from its first line) and its sections. A heading is given whole,
-- without section.
passages :: Lang -> [T.Text] -> T.Text -> [AT.Section] -> [Passage]
passages lang terms content secs =
  take maxPassages
    [ if heading then Passage n Nothing (T.strip l) else Passage n (sectionOf n) (window ws i)
    | (n, l) <- zip [1 ..] (T.lines content)
    , let heading = n `elem` map AT.sectionFrom secs
    , let ws = T.words l
    , i : _ <- [ [ j | (j, wts) <- zip [0 ..] (wordsTerms (alg lang) ws)
                     , any (`S.member` termSet) wts ] ] ]
  where
    termSet = S.fromList terms
    -- the innermost section of the line, the one starting last before it
    sectionOf n = case sortOn (Down . AT.sectionFrom)
                         [ s | s <- secs, AT.sectionFrom s <= n, n <= AT.sectionTo s ] of
      s : _ -> Just (AT.sectionTitle s)
      []    -> Nothing
    window ws i =
      let start = max 0 (i - passageBefore)
          shown = take (passageBefore + passageAfter) (drop start ws)
      in T.unwords $ [ "…" | start > 0 ] ++ shown
                     ++ [ "…" | start + length shown < length ws ]

-- | Passages of a page, and words of a passage before and after its first
-- term
maxPassages, passageBefore, passageAfter :: Int
maxPassages = 3
passageBefore = 8
passageAfter = 24

-- | What a query finds (see 'findHits')
data Found = Found
  { foundTerms :: [(T.Text, T.Text)]  -- ^ the terms of its words, each one with its word
  , foundMissing :: [T.Text]          -- ^ its words whose terms no page contains
  , foundHits :: [Hit]                -- ^ the pages found, the best first
  }

-- | What a query (in this lang) finds among these pages (of the index
-- given): the union of its terms, the pages with more terms first, then by
-- score (with few pages, the IDF of a term in half of them or more is 0 or
-- less, so the score alone could put a page with fewer terms first),
-- without those that have an excluded word or miss a phrase. The fields of
-- the terms are only computed for the pages shown (lazily).
findHits :: PagesDB -> S.Set PageUID -> Lang -> Query -> Found
findHits db selection lang q = Found terms missing hits
  where
    termsOf ws = [ (t, w) | w <- ws, t <- extractTerms (alg lang) w ]
    terms = termsOf (queryWords q)
    engine = searchEngine db
    excluded = S.fromList [ uid | (uid, _, _) <- explainPages engine (map fst $ termsOf $ queryExcluded q) ]
    candidates = [ c | c@(uid, _, _) <- explainPages engine (map fst terms), S.member uid selection ]
    found = S.fromList (concat [ ts | (_, _, ts) <- candidates ])
    missing = [ w | w <- nubOrd (map snd terms)
                  , not (any (`S.member` found) [ t | (t, w') <- terms, w' == w ]) ]
    hits = sortOn (\h -> (Down (length $ hitTerms h), Down (hitScore h)))
           [ Hit p score ts (termFields p ts)
           | (uid, score, ts) <- candidates, not (S.member uid excluded)
           , Just p <- [RDI.findDoc (pagesIndex db) uid]
           , all (hasPhrase p) (queryPhrases q) ]

-- | The answer to a search, before its text (see 'searchText')
data SearchAnswer = SearchAnswer
  { saQuery :: T.Text                 -- ^ the query, as written
  , saLang :: Lang                    -- ^ the lang of its terms
  , saFound :: Found                  -- ^ what it finds
  , saResults :: [(Hit, [Passage])]   -- ^ the pages shown, with their passages
  }

-- | Text of the results: a first line with the number of pages found, the
-- query and its lang (and the words found in no page), then each page (see
-- 'AT.pagesText'), its title, the terms it contains (shown by the words of
-- the query that give them) and where, then on their own lines its day,
-- tags, size, summary, the given fields (those of "show") and its passages,
-- and a blank line
searchText :: (Page -> [(T.Text, T.Text)]) -> SearchAnswer -> T.Text
searchText fields (SearchAnswer query lang (Found terms missing hits) results) =
  T.unlines $ header : concatMap hitLines results
  where
    total = length hits
    n = length (nubOrd $ map fst terms)
    wordOf t = fromMaybe t (lookup t terms)
    shown = length results
    header = T.concat $
      [ countText total "page", " for ", query
      , " (", langName lang, ")" ]
      ++ [ ", best first" | total > 1 ]
      ++ [ T.concat [ ", ", tshow shown
                    , " shown (limit): use more precise words or filters, or raise limit" ]
         | shown < total ]
      ++ [ "; not found: " <> T.intercalate ", " missing | not (null missing) ]
    hitLines (h, ps) =
      let p = hitPage h
      in T.concat
           [ AT.pageRef p, "  ", pageTitle p, "  [match "
           , tshow (length $ hitTerms h), "/", tshow n
           , if length (hitTerms h) < n
             then " (" <> T.intercalate ", " (map wordOf $ hitTerms h) <> ")" else ""
           , " in ", T.intercalate "+" (map fieldName $ hitFields h), "]" ]
         : "  modified: " <> AT.dayText (pageMTime p)
         : "  tags: " <> T.intercalate ", " (map AT.tagText $ pageTags p)
         : "  content_size: " <> AT.sizeText (pageContentSize p) (pageContentLines p)
         : [ "  summary: " <> s | Just s <- [pageSummary p] ]
         ++ [ T.concat ["  ", f, ": ", v] | (f, v) <- fields p ]
         ++ [ T.concat [ "  l.", tshow (passageLine x)
                       , maybe "" (\s -> " § " <> s) (passageSection x), ": ", passageText x ]
            | x <- ps ]
         ++ [""]

    fieldName f = case f of
      TitleField   -> "title"
      TagsField    -> "tags"
      SummaryField -> "summary"
      ContentField -> "content"
