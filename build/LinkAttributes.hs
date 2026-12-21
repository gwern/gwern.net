{-# LANGUAGE OverloadedStrings #-}
-- The Markdown audit sees every link. Only the directory writer applies
-- changes, and only to the order-independent vocabulary it produces.
module LinkAttributes (canonicalDirectoryLink, linkAttributeWarnings) where

import Data.List (sort, sortOn)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Text as T
import Text.Pandoc.Definition (Inline(Link))

data OrderingCheck = Ordered | Repeated | Review | Reorder Inline

check :: Inline -> OrderingCheck
check (Link (ident,classes,pairs) label target)
    | nubOrd classes /= classes || nubOrd keys /= keys = Repeated
    | classes == sortedClasses && keys == sort keys = Ordered
    | all (`elem` knownClasses) classes && all (`elem` knownKeys) keys =
        Reorder (Link (ident, sortedClasses, sortOn fst pairs) label target)
    | otherwise = Review
  where
    sortedClasses = sort classes
    keys = map fst pairs
    -- Other consumers may select the first matching class (e.g. icon-*),
    -- and the HTML writer can map different keys to the same data-* name.
    knownClasses =
      ["directory-indexes-downwards","directory-indexes-sideways","directory-indexes-upwards",
       "icon-not","id-not","include","include-annotation","include-content","include-content-core",
       "include-even-when-collapsed","include-lazy","include-strict","link-annotated","link-annotated-not",
       "link-annotated-partial","link-modified-recently","link-modified-recently-not","link-page","link-tag"]
    knownKeys = ["rel","link-icon","link-icon-color","link-icon-type","data-include-selector-not"]
check _ = Ordered

canonicalDirectoryLink :: Inline -> Inline
canonicalDirectoryLink x = case check x of
    Reorder y -> y
    _ -> x

linkAttributeWarnings :: Inline -> [T.Text]
linkAttributeWarnings link@(Link _ _ (url,_)) = case check link of
    Ordered -> []
    Repeated -> ["duplicate class or attribute key on " <> url]
    Review -> ["review link attribute order on " <> url]
    Reorder _ -> ["noncanonical link attribute order on " <> url]
linkAttributeWarnings _ = []
