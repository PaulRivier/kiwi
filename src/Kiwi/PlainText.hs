-- | The plain text of a Pandoc document, without formatting: for the
-- index, the search, the table of contents, the alt attributes
module Kiwi.PlainText
  ( pageContent
  , inlinesText
  ) where

import qualified Data.Text as T
import qualified Text.Pandoc.Definition as PD
import qualified Text.Pandoc.Walk as PW


-- | Text of the page content, for indexing and search excerpts. The blocks
-- (paragraphs, headers, table cells, lines…) are separated by a space, so
-- that the last word of a block is not stuck to the first one of the next.
-- A new text, never a slice of the texts of the document (those of
-- commonmark are slices of a copy of the whole content): 'inlinesText'
-- joins several pieces, since every block is between two spaces.
pageContent :: PD.Pandoc -> T.Text
pageContent = T.unwords . T.words . inlinesText . PW.walk spaced
  where
    spaced :: PD.Block -> PD.Block
    spaced b = case b of
      PD.Plain is          -> PD.Plain (sp is)
      PD.Para is           -> PD.Para (sp is)
      PD.Header n a is     -> PD.Header n a (sp is)
      PD.LineBlock ls      -> PD.LineBlock (map sp ls)
      PD.DefinitionList ds -> PD.DefinitionList [ (sp t, d) | (t, d) <- ds ]
      _                    -> b
    sp is = PD.Space : is ++ [PD.Space]

-- | Text of the inlines of a document or of a part of it, at any depth,
-- without formatting (index, table of contents, alt attributes)
inlinesText :: PW.Walkable PD.Inline a => a -> T.Text
inlinesText = PW.query textOf
  where
    textOf :: PD.Inline -> T.Text
    textOf (PD.Str s)    = s
    textOf (PD.Code _ s) = s
    textOf (PD.Math _ s) = s
    textOf PD.Space      = " "
    textOf PD.SoftBreak  = " "
    textOf PD.LineBreak  = " "
    textOf _          = ""
