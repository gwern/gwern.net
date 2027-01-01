{-# OPTIONS_GHC -Wno-orphans #-}
-- | URL literals, & their concatenation, in the tests: `import PathLiteral ()`. Not for the site's own code, where it would let a pattern `""` of a `Path` compile,
-- which crashes on every call (see `Path`).
module PathLiteral () where

import Data.String (IsString(fromString))
import qualified Data.Text as T (pack)

import Path (mapPath, pathText, toPath, Path)

instance Semigroup Path where a <> b = mapPath (<> pathText b) a
instance IsString Path where fromString = toPath . T.pack -- OK: a literal
