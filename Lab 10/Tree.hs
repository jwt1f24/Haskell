data Tree a = Leaf a | Node (Tree a) a (Tree a) deriving (Eq, Show)

 -- BUGGY: three faults hidden here
occurs :: Ord a => a -> Tree a -> Bool
occurs x (Leaf y) = x == y
occurs x (Node l v r)
 | x == v = True
 | x < v = occurs x l       -- fault 1 (direction, `r` changed to `l`)
 | otherwise = occurs x r   -- fault 2 (direction, `l` changed to `r`)
                            -- fault 3: missing base/edge case? (nothing)

-- Tests.hs
t1 = occurs 5 (Node (Leaf 3) 5 (Leaf 8)) == True
t2 = occurs 3 (Node (Leaf 3) 5 (Leaf 8)) == True
t3 = occurs 8 (Node (Leaf 3) 5 (Leaf 8)) == True
t4 = occurs 4 (Node (Leaf 3) 5 (Leaf 8)) == False

-- regression test
t5 = occurs 7 (Leaf 7) == True