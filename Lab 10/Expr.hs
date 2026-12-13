module Expr where

data Expr = Val Int | Add Expr Expr | Sub Expr Expr deriving (Eq, Show)

-- BUGGY
foldExpr :: (Int -> b) -> (b -> b -> b) -> (b -> b -> b) -> Expr -> b
foldExpr v a s (Val n) = v n
foldExpr v a s (Add l r) = a (foldExpr v a s l) (foldExpr v a s r)
foldExpr v a s (Sub l r) = s (foldExpr v a s l) (foldExpr v a s r)

-- count nodes
size :: Expr -> Int
size = foldExpr (const 1) (\l r -> l + r + 1) (\l r -> l + r + 1)
-- overcounts?

eval :: Expr -> Int
eval = foldExpr id (+) (-)
