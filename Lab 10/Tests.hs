module Tests where
import Tree
import Expr
import Prop
import Functor

-- test cases for Tree.hs
t1 = occurs 5 (Node (Leaf 3) 5 (Leaf 8)) == True
t2 = occurs 3 (Node (Leaf 3) 5 (Leaf 8)) == True
t3 = occurs 8 (Node (Leaf 3) 5 (Leaf 8)) == True
t4 = occurs 4 (Node (Leaf 3) 5 (Leaf 8)) == False

-- regression test
t5 = occurs 7 (Leaf 7) == True

-- foldTree test
t6 = flatten (Node (Leaf 3) 5 (Leaf 8)) == [3, 5, 8]

-- size test
t7 = size (Val 5) == 1
t8 = size (Add (Val 1) (Val 2)) == 3
t9 = size (Sub (Add (Val 1) (Val 2)) (Val 3)) == 5


-- prop test
data Step = GoNot | GoAndL | GoAndR | GoImpL | GoImpR deriving Eq

-- refer every variable occurrence with root path
paths :: Prop -> [(Char, [Step])]
paths (Const _) = []
paths (Var c) = [(c, [])]
paths (Not p) = [(c, GoNot  : s) | (c, s) <- paths p]
paths (And p q) = [(c, GoAndL : s) | (c, s) <- paths p] ++ [(c, GoAndR : s) | (c, s) <- paths q]
paths (Imply p q) = [(c, GoImpL : s) | (c, s) <- paths p] ++ [(c, GoImpR : s) | (c, s) <- paths q]

-- positive even steps on the path
isPos :: [Step] -> Bool
isPos s = even (length (filter (`elem` [GoNot, GoImpL]) s))

refForm :: Prop -> String
refForm p
 | null ps        = "mixed"
 | all id ps      = "positive"
 | all not ps     = "negative"
 | otherwise      = "mixed"
 where ps = map (isPos . snd) (paths p)

-- every Prop up to a given depth over variables p, q
props :: Int -> [Prop]
props 0 = [Const True, Var 'p', Var 'q']
props n = sub ++ [Not a | a <- sub]
              ++ [And a b | a <- sub, b <- sub]
              ++ [Imply a b | a <- sub, b <- sub]
  where sub = props (n - 1)

prop_agrees :: Bool
prop_agrees = all (\p -> getForm p == refForm p) (props 2)

-- regression tests
t10 = getForm (Not (Not (Var 'X'))) == "positive"
t11 = getForm (Imply (Var 'p') (Var 'q')) == "mixed"
t12 = getForm (Not (Var 'p')) == "negative"


-- functor test
t13 = fmap (+1) (P ("a", 2)) == P ("a", 3)
t14 = fmap id (P ("a", 2)) == P ("a", 2) -- identity law
t15 = fmap ((+1) . (*2)) (P ("a", 5)) == (fmap (+1) . fmap (*2)) (P ("a", 5)) -- composition law
t16 = runF (fmap (+1) (F (*2))) 5 == 11 -- worked example for Fun
t17 = runF (fmap id (F (*2))) 5 == runF (F (*2)) 5 

