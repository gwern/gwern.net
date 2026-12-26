-- | The key of a page in the metadata databases (#26). A link's text & its key are both `T.Text`, & a lookup with the text alone
-- quietly misses if it is spelled otherwise ('https://gwern.net/foo', '…/Foo_%28bar%29', '…?utm_source=x'). `LinkKey` is only made
-- by `toKey`, which respells, so a map keyed by it cannot be asked the wrong question.
--
-- `toKey` never fails: it says how a page is spelled, not that there is one. A database's keys pass through it as well when read,
-- so that a badly spelled one is still found (& `test-all` reports it, from the file).
module Metadata.LinkKey (LinkKey, toKey, keyText) where

import qualified Data.Text as T (Text)

import Metadata.URLCruft (canonicalURL)

newtype LinkKey = LinkKey T.Text deriving (Eq, Ord)

instance Show LinkKey where show (LinkKey url) = show url

toKey :: T.Text -> LinkKey
toKey = LinkKey . canonicalURL

keyText :: LinkKey -> T.Text
keyText (LinkKey url) = url
