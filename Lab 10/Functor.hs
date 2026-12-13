module Functor where

data Pair a b = P (a, b) deriving (Show, Eq)
data Fun a b = F (a -> b)

-- second component
instance Functor (Pair a) where fmap f (P (x, y)) = P (x, f y)

-- post-composition
instance Functor (Fun a) where fmap f (F g) = F (f . g)

-- test helper
runF :: Fun a b -> a -> b
runF (F g) = g
