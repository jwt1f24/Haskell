module Main where
import Data.Char (chr, ord, isUpper, isLower, isAlpha, toLower)
import System.Environment (getArgs)

data Mode = Encrypt | Decrypt | Crack deriving (Eq, Show)
data Cipher = Caesar | Vigenere deriving (Eq, Show)

-- body
-- shift a character by `n` positions
shiftChar :: Int -> Char -> Char
shiftChar n c
 | isUpper c = rotate 'A'
 | isLower c = rotate 'a'
 | otherwise = c 
 where
  rotate base = chr (ord base + (ord c - ord base + n) `mod` 26)

-- caesar cipher, shift every character by the same `n`
caesar :: Int -> String -> String
caesar n = map (shiftChar n)

-- convert key character to shift amount
keyShift :: Char -> Int
keyShift k = ord (toLower k) - ord 'a'

-- apply vigenere shift
shiftVigenere :: Int -> String -> String -> String
shiftVigenere _ [] str = str
shiftVigenere sign key str = go (cycle key) str
 where
  go _ [] = []
  go ks@(k:rest) (c:cs)
   | isAlpha c = shiftChar (sign * keyShift k) c : go rest cs
   | otherwise = c : go ks cs
  go [] cs = cs

-- encrypt with vigenere key
vigenere :: String -> String -> String
vigenere = shiftVigenere 1

-- decrypt with vigenere key
unvigenere :: String -> String -> String
unvigenere = shiftVigenere (-1)

-- compare letter count to frequency table
chiSquared :: String -> Double
chiSquared = n

-- try shifts 0 to 25
crackCaesar :: String -> [(Int, Double, String)]
crackCaesar = n

-- pattern matching on argument list
parseArgs :: [String] -> Maybe (Mode, Cipher, [String])
parseArgs = n

main :: IO ()
main = putStrLn "Work in progress"
