module LTree where

data LTree a = Leaf a | Node (LTree a) (LTree a) deriving (Eq, Show)

-- A Zipper adapted from the lecture (for the standard Tree). It compiles,
-- but is WRONG for LTree because Node has no value field and two children only.
type LTreeZ a = (LTree a, [Crumb a])
data Crumb a = L (LTree a) | R (LTree a) deriving (Eq, Show)
-- which side we came from

-- zipper functions
toZipper :: LTree a -> LTreeZ a
toZipper t = (t, [])

fromZipper :: LTreeZ a -> LTree a
fromZipper (t, bs) = plug t bs

-- BUGGY: reconstructs Node with the same subtree on both sides
plug :: LTree a -> [Crumb a] -> LTree a
plug t [] = t
plug t (L r : bs) = plug (Node t r) bs -- fault: sibling lost / duplicated
plug t (R l : bs)= plug (Node l t) bs -- fault: same

-- directions
goLeft, goRight, goUp :: LTreeZ  a -> Maybe (LTreeZ a)
goLeft (Node l r, bs) = Just (l, L r : bs)
goLeft _ = Nothing
goRight (Node l r, bs) = Just (r, R l : bs)
goRight _ = Nothing
goUp (t, L r : bs) = Just (Node t r, bs)
goUp (t, R l : bs) = Just (Node l t, bs)
goUp (_, []) = Nothing

-- to leftmost or rightmost leaf
goDown :: LTreeZ a -> LTreeZ a
goDown z = maybe z goDown (goLeft z)

modifyZ :: (a -> a) -> LTreeZ a -> LTreeZ a
modifyZ f (Leaf x, bs) = (Leaf (f x), bs)
modifyZ _ z = z

-- next leaf to right or prev to left
nextLeaf :: LTreeZ a -> Maybe (LTreeZ a)
nextLeaf z = up z
 where
  up (t, L r : bs) = Just (goDown (r, R t : bs))
  up (t, R l : bs) = up (Node l t, bs)
  up (_, []) = Nothing

goDownR :: LTreeZ a -> LTreeZ a
goDownR z = maybe z goDownR (goRight z)

prevLeaf :: LTreeZ a -> Maybe (LTreeZ a)
prevLeaf z = up z
 where
  up (t, R l : bs) = Just (goDownR (l, L t : bs))
  up (t, L r : bs) = up (Node t r, bs)
  up (_, []) = Nothing

-- increment second leftmost and rightmost leaves
inc2LR :: LTree Int -> LTree Int
inc2LR t = fromZipper (inc2R (inc2R (toZipper t)))
 where
  inc2L z = case nextLeaf (goDown z) of
   Just z' -> rewind (modifyZ (+1) z')
   Nothing -> z
  inc2R z = case prevLeaf (goDownR (rewind z)) of
   Just z' -> modifyZ (+1) z'
   Nothing -> z
  rewind z = maybe z rewind (goUp z)
