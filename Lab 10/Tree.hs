module Tree where

-- TASK 1
data Tree a = Leaf a | Node (Tree a) a (Tree a) deriving (Eq, Show)

 -- BUGGY: three faults hidden here
occurs :: Ord a => a -> Tree a -> Bool
occurs x (Leaf y) = x == y
occurs x (Node l v r)
 | x == v = True
 | x < v = occurs x l       -- fault 1 (direction, `r` changed to `l`)
 | otherwise = occurs x r   -- fault 2 (direction, `l` changed to `r`)
                            -- fault 3: missing base/edge case? (nothing)

-- TASK 2
-- BUGGY: argument order and a swapped branch
foldTree :: (a -> b) -> (b -> a -> b -> b) -> Tree a -> b
foldTree f g (Leaf x) = f x
foldTree f g (Node l v r) = g (foldTree f g l) v (foldTree f g r)

-- looks ok but the given flatten uses it wrongly:
flatten :: Tree a -> [a]
flatten t = foldTree (\x -> [x]) (\l v r -> l ++ [v] ++ r) t
-- fault: reversed (fix: change `r ++ [v] ++ l` to `l ++ [v] ++ r`)
