-- | The key of a page in the metadata databases (#26). A link's text & its key are both `T.Text`, & a lookup with the text alone
-- quietly misses if it is spelled otherwise ('https://gwern.net/foo', '…/Foo_%28bar%29', '…?utm_source=x'). `LinkKey` is only made
-- by `toKey`, which respells, so a map keyed by it cannot be asked the wrong question.
--
-- `toKey` never fails: it says how a page is spelled, not that there is one. A database's keys pass through it as well when read,
-- so that a badly spelled one is still found (& `test-all` reports it, from the file).
--
-- A `LinkKey` may name a place in a page ('/gpt-3#prompts'), which can have a record of its own. The page itself is a `PageKey`,
-- a separate type since a map by page which is asked for a place finds nothing: only `pageOf` makes one, which cuts the link.
module Metadata.LinkKey (keyText, pageKey, pageOf, pageText, toKey, LinkKey, PageKey) where

import qualified Data.Text as T (Text)

import Metadata.URLCruft (canonicalURL)
import URLParts (pagePart)

newtype LinkKey = LinkKey T.Text deriving (Eq, Ord)

instance Show LinkKey where show (LinkKey url) = show url

toKey :: T.Text -> LinkKey
toKey = LinkKey . canonicalURL

keyText :: LinkKey -> T.Text
keyText (LinkKey url) = url

newtype PageKey = PageKey LinkKey deriving (Eq, Ord, Show)

-- | > pageOf (toKey "/improvement#microsoft") → "/improvement"
pageOf :: LinkKey -> PageKey
pageOf = PageKey . toKey . pagePart . keyText -- (respelled, as the title of a Wikipedia page may be only canonical alone)

pageKey :: PageKey -> LinkKey
pageKey (PageKey key) = key

pageText :: PageKey -> T.Text
pageText = keyText . pageKey
