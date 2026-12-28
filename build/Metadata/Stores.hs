{-# LANGUAGE DeriveTraversable #-}
-- Traversal order is both lookup precedence and safe installation order.
module Metadata.Stores (at, enumerate, filename, owners, update, Owner(..), Stores(auto, full, half, Stores)) where

data Owner = Me | Full | Half | Auto deriving (Eq, Show)
data Stores a = Stores { me, full, half, auto :: a }
  deriving (Eq, Show, Functor, Foldable, Traversable)

owners :: Stores Owner
owners = Stores Me Full Half Auto

filename :: Owner -> FilePath
filename Me = "me.gtx"
filename Full = "full.gtx"
filename Half = "half.gtx"
filename Auto = "auto.gtx"

at :: Owner -> Stores a -> a
at Me = me
at Full = full
at Half = half
at Auto = auto

update :: Owner -> (a -> a) -> Stores a -> Stores a
update Me f s = s { me = f (me s) }
update Full f s = s { full = f (full s) }
update Half f s = s { half = f (half s) }
update Auto f s = s { auto = f (auto s) }

enumerate :: Stores a -> Stores (Owner, a)
enumerate s = fmap (\o -> (o, at o s)) owners
