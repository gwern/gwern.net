-- | The URL of a link or annotation: a site path ('/doc/foo.pdf') or a URL. It is never empty, so a function which takes one need not check.
--
-- It is an identifier, *not* something to hand to the filesystem (that is `RepoFile`), & it is not respelled (that is `LinkKey`, the key of a
-- database). Text becomes a `Path` where it comes in (a record of a GTX file, a link of a page, an argument), & stays one.
--
-- There is no `IsString`: with it, a pattern `""` would compile, & then crash on every call.
module Path (keyPath, mapPath, parsePath, pathKey, pathText, toPath, Path) where

import Control.DeepSeq (NFData(rnf))
import qualified Data.Aeson as JSON (ToJSON(toJSON))
import qualified Data.Binary as DB (get, put, Binary)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (null, Text)
import GHC.Stack (HasCallStack)

import Metadata.LinkKey (keyText, toKey, LinkKey)

newtype Path = Path T.Text deriving (Eq, Ord)

-- As the text alone, in messages & in the caches (whose formats predate this type):
instance Show Path where showsPrec n = showsPrec n . pathText
instance Read Path where readsPrec n s = [(url, rest) | (text, rest) <- readsPrec n s, Just url <- [parsePath text]]
instance DB.Binary Path where
  put = DB.put . pathText
  get = maybe (fail "Path: an empty URL or path") pure . parsePath =<< DB.get
instance JSON.ToJSON Path where toJSON = JSON.toJSON . pathText
instance NFData Path where rnf = rnf . pathText

parsePath :: T.Text -> Maybe Path
parsePath url | T.null url = Nothing
              | otherwise  = Just (Path url)

-- | For text which cannot be empty: if it is, that is a bug in the caller, & fatal.
toPath :: HasCallStack => T.Text -> Path
toPath = fromMaybe (error "Path.toPath: an empty URL or path") . parsePath

pathText :: Path -> T.Text
pathText (Path url) = url

-- | Respell it. (Fatal if nothing is left.)
mapPath :: HasCallStack => (T.Text -> T.Text) -> Path -> Path
mapPath f = toPath . f . pathText

pathKey :: Path -> LinkKey
pathKey = toKey . pathText

keyPath :: HasCallStack => LinkKey -> Path
keyPath = toPath . keyText
