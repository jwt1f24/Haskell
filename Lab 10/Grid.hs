module Grid where

type ListZipper a = ([a], [a])
-- (ys, xs) ≙ reverse xs ++ ys, head at head ys

type ListListZipper a = (ListZipper a, [[a]], [[a]])
-- ((ys, xs), uss, dss) ≙ reverse uss ++ [reverse xs ++ ys] ++ dss

type Grid a = ListListZipper a

-- zipper function
zipUp :: ListZipper a -> [a]
zipUp (ys, xs) = reverse xs ++ ys

zipDown :: [a] -> ListZipper a
zipDown row = (row, [])

-- grid function
toGrid :: [[a]] -> Grid a
toGrid (r:rs) = (zipDown r, [], rs)

fromGrid :: Grid a -> [[a]]
fromGrid (z, uss, dss) = reverse uss ++ [zipUp z] ++ dss

-- direction movement
goLeft, goRight, goUp, goDown :: Grid a -> Grid a

goLeft ((ys, x:xs), uss, dss) = ((x:ys, xs), uss, dss)
goLeft g = g

goRight ((y:z:ys, xs), uss, dss) = ((z:ys, y:xs), uss, dss)
goRight g = g

goUp (z, u:uss, dss) = (zipDown u, uss, zipUp z : dss)
goUp g = g

goDown (z, uss, d:dss) = (zipDown d, zipUp z : uss, dss)
goDown g = g

-- helper test
pos :: Grid a -> (Int, Int)
pos ((_, xs), uss, _) = (length uss, length xs)

focus :: Grid a -> a
focus ((y:_, _), _, _)  = y
