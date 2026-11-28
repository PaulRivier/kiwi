-- | The orders of the lists shown to the users and the agents: sources,
-- keys, tags and values of the metadata, titles
module Kiwi.Order
  ( textOrder
  , keyOrder
  , segOrder
  ) where

import qualified Data.Text as T

import           Kiwi.Search (stripAccents)
import qualified Kiwi.Types as K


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

-- | Order of a segment of a tag: without case nor accents, the raw segment
-- breaking ties, so that a tag is followed by its sub-tags
segOrder :: T.Text -> (T.Text, T.Text)
segOrder seg = (textOrder seg, seg)
