module LTreeTests where
import LTree

big :: LTree Int
big = Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))

-- test cases for LTree
t1 = fromZipper (toZipper big) == big
t2 = fromZipper (toZipper (Leaf 5)) == Leaf 5
t3 = (goLeft (toZipper big) >>= goUp) == Just (toZipper big)
t4 = inc2LR big == Node (Node (Leaf 1) (Leaf 3)) (Node (Leaf 4) (Leaf 4))
t5 = inc2LR (Leaf 1) == Leaf 1
