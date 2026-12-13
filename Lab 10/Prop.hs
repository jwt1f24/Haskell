module Prop where

data Prop = Const Bool | Var Char | Not Prop
 | And Prop Prop | Imply Prop Prop deriving (Eq, Show, Read)

-- pair negation with variables
polarity :: Bool -> Prop -> [(Char, Bool)]
polarity _ (Const _) = []
polarity b (Var c) = [(c, b)]
polarity b (Not p) = polarity (not b) p
polarity b (And p q) = polarity b p ++ polarity b q
polarity b (Imply p q) = polarity (not b) p ++ polarity b q 

-- check for positives and negatives
getForm :: Prop -> String
getForm p = case map snd (polarity True p) of
  ps | null ps || (or ps && not (and ps)) -> "mixed"
     | and ps -> "positive"
     | otherwise -> "negative"

