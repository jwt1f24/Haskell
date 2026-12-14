module Tree where

-- TASK 1
data Tree a = Leaf a | Node (Tree a) a (Tree a) deriving (Eq, Show)

occurs :: Ord a => a -> Tree a -> Bool
occurs x (Leaf y) = x == y
occurs x (Node l v r)
 | x == v = True
 | x < v = occurs x l
 | otherwise = occurs x r

-- TASK 2
foldTree :: (a -> b) -> (b -> a -> b -> b) -> Tree a -> b
foldTree f g (Leaf x) = f x
foldTree f g (Node l v r) = g (foldTree f g l) v (foldTree f g r)

flatten :: Tree a -> [a]
flatten t = foldTree (\x -> [x]) (\l v r -> l ++ [v] ++ r) t
