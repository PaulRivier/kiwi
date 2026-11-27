-- | Related pages: the pages that look like a page, by their keywords, their
-- tags and the custom metadata with a @relating: WEIGHT@ in @kiwi.ini@. Each
-- page is a set of weighted features, the keys of these fields in the index
-- of the pages, and two pages are as close as the cosine of their sets. The
-- index gives the pages of each feature; the norm of each page is computed
-- with its keywords, after each load ('withKeywords'). Design in
-- @CLAUDE/projects/pages-connexes-2026-11-23.md@ (iteration 7) and
-- @CLAUDE/projects/docindex-vues-2026-11-24.md@. The same similarity
-- chooses the folder of a new page ('newPageFolder', design in
-- @CLAUDE/projects/better-file-location.md@).
module Kiwi.Related
  ( withKeywords
  , relatedPages
  , newPageFolder
  , maxRelated      -- exported for tests
  , chooseFolder    -- exported for tests
  , minVotingPages  -- exported for tests
  ) where

import           Data.List (find, sortOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (isJust)
import           Data.Ord (Down (..))
import qualified Data.Set as S
import qualified System.FilePath as FP

import           Kiwi.Types
import qualified Utils.DocIndex.Restricted as RDI

-- | At most this number of related pages
maxRelated :: Int
maxRelated = 5

-- | A related page has at least this similarity (between 0 and 1), so that
-- one common tag of many pages does not bring them all
minSimilarity :: Double
minSimilarity = 0.2

-- | The weight of the features of a field: keywords 3, tags (each tag and
-- its parents) 5, the values of a custom field the weight of its
-- @relating@; none for the other fields
fieldWeight :: [CustomMetaConfig] -> MetaField -> Maybe Double
fieldWeight config f = case f of
  FieldKeyword -> Just 3
  FieldTag -> Just 5
  FieldCustom n -> case find ((== n) . cmcName) config of
    Just c | cmcRelating c > 0 -> Just (cmcRelating c)
    _ -> Nothing
  _ -> Nothing

-- | The features of a page with their weight, given the keys of a field of
-- a page in the index: those of the weighted fields
pageFeatures :: [CustomMetaConfig] -> (MetaField -> Page -> [DocIndexKey]) -> Page
             -> [((MetaField, DocIndexKey), Double)]
pageFeatures config keys p =
  [ ((f, k), w) | f <- FieldKeyword : FieldTag : map (FieldCustom . cmcName) config
                , Just w <- [fieldWeight config f], k <- keys f p ]

-- | The page with these keywords, and the sum of the squares of the weights
-- of its features ('pageRelatedNorm'), given the keys of a field of a page
-- in the index: the only way to give a page its keywords, so that its norm
-- follows them
withKeywords :: [CustomMetaConfig] -> (MetaField -> Page -> [DocIndexKey]) -> [Keyword] -> Page
             -> Page
withKeywords config keys ks p =
  p' { pageRelatedNorm = sum [ w * w | (_, w) <- pageFeatures config keys p' ] }
  where p' = p { pageKeywords = ks }

-- | The pages related to a page (itself left out), among the pages of the
-- index that the predicate keeps, the closest first (then by title), at
-- most 'maxRelated', at least 'minSimilarity'. The similarity of two pages
-- is the cosine of their features: only the pages with a common feature
-- are compared, found by the index for each feature of the page, which
-- give the products of the weights of the common features (the same weight
-- in both pages).
relatedPages :: [CustomMetaConfig] -> RDI.RestrictedDocIndex Page PageUID MetaField DocIndexKey
             -> (PageUID -> Bool) -> Page -> [Page]
relatedPages config idx kept p =
  map snd $ take maxRelated $ sortOn (\(s, q) -> (Down s, pageTitle q, pageUID q))
    [ (s, q) | (q, s) <- similarPages config idx p, kept (pageUID q) ]

-- | The pages of the index that have a similarity of at least
-- 'minSimilarity' with a page (itself left out), with that similarity (see
-- 'relatedPages'); the page needs not be in the index
similarPages :: [CustomMetaConfig] -> RDI.RestrictedDocIndex Page PageUID MetaField DocIndexKey
             -> Page -> [(Page, Double)]
similarPages config idx p =
  [ (q, s) | (u, d) <- M.toList products, Just q <- [RDI.findDoc idx u]
           , let s = d / sqrt (pageRelatedNorm p * pageRelatedNorm q)
           , s >= minSimilarity ]
  where
    products = M.fromListWith (+)
      [ (u, w * w) | ((f, k), w) <- pageFeatures config (RDI.docFieldKeys idx) p
                   , u <- S.toList (RDI.lookupIndex idx f k), u /= pageUID p ]

-- The folder of a new page: four values, constants to adjust with use (they
-- are documented in the README, "Create pages in the browser"); the
-- similarity of a page that votes is at least 'minSimilarity', as for the
-- related pages.

-- | No folder is chosen for a new page when its source has fewer pages that
-- vote (see 'newPageFolder'): too few pages filed by someone to learn from
minVotingPages :: Int
minVotingPages = 20

-- | No folder is chosen for a new page when the sum of the similarities of
-- the pages that vote for it is lower (see 'chooseFolder'): one page very
-- close, or a few pages rather close; one page barely similar is not enough
minFolderMass :: Double
minFolderMass = 0.5

-- | The choice goes down into a sub-folder when it holds more than this part
-- of the votes of its parent (see 'chooseFolder'): a majority, so that one
-- sub-folder at most can get it
folderMajority :: Double
folderMajority = 0.5

-- | The folder of a new page (from the top of its source), chosen by the
-- pages of its source that look like it (see 'similarPages' and
-- 'chooseFolder'), given the index of the pages of the source, with its
-- keywords and norm (see 'withKeywords'), and the folder for which each
-- page of the source votes: Nothing for those that do not vote (at the top
-- of the source, for instance). Nothing when the source has fewer than
-- 'minVotingPages' that vote, or when they choose no folder.
newPageFolder :: [CustomMetaConfig] -> RDI.RestrictedDocIndex Page PageUID MetaField DocIndexKey
              -> (Page -> Maybe FP.FilePath) -> Page -> Maybe FP.FilePath
newPageFolder config idx folderOf p
  | length (filter (isJust . folderOf) (RDI.documentsList idx)) < minVotingPages = Nothing
  | otherwise = chooseFolder [ (d, s) | (q, s) <- similarPages config idx p, Just d <- [folderOf q] ]

-- | The folder chosen by votes: the folder of each page that votes (from the
-- top of the source, not the top itself) with its similarity. Each vote
-- counts for its folder and its parents; from the top, the choice goes down
-- into the sub-folder that holds more than 'folderMajority' (half) of the
-- votes of the folder, while there is one. Nothing when the sum of the votes is lower than
-- 'minFolderMass', or when no sub-folder of the top holds more than half of
-- them.
chooseFolder :: [(FP.FilePath, Double)] -> Maybe FP.FilePath
chooseFolder votes
  | sum (map snd votes) < minFolderMass = Nothing
  | otherwise = case down [ (FP.splitDirectories d, s) | (d, s) <- votes ] of
      []   -> Nothing
      segs -> Just (FP.joinPath segs)
  where
    down vs =
      let mass = sum (map snd vs)
          children = M.fromListWith (+) [ (seg, s) | (seg : _, s) <- vs ]
      in case [ c | (c, m) <- M.toList children, m > folderMajority * mass ] of
           c : _ -> c : down [ (rest, s) | (c' : rest, s) <- vs, c' == c ]
           []    -> []
