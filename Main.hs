module Main where
import Data.Char (chr, ord, isUpper, isLower, isAlpha, toLower)
import Data.List (sortOn)
import System.Environment (getArgs)
import Text.Read (readMaybe)

data Mode = Encrypt | Decrypt | Crack deriving (Eq, Show)
data Cipher = Caesar | Vigenere deriving (Eq, Show)
data Command = Run Mode Cipher String String | CrackCmd String deriving (Show)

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

-- letter frequency from a-z
letterFreq :: [Double]
letterFreq =
 [ 8.17, 1.49, 2.78, 4.25, 12.70, 2.23, 2.02, 6.09, 6.97
 , 0.15, 0.77, 4.03, 2.41, 6.75, 7.51, 1.93, 0.10, 5.99
 , 6.33, 9.06, 2.76, 0.98, 2.36, 0.15, 1.97, 0.07 ]

-- count letter appearances
letterCount :: String -> [Int]
letterCount s = [length (filter (== l) lowered) | l <- ['a'..'z']]
 where lowered = map toLower (filter isAlpha s)

-- compare letter count to frequency table
chiSquared :: String -> Double
chiSquared s
 | total == 0 = 1 / 0
 | otherwise = sum (zipWith term counts letterFreq)
 where
  counts = letterCount s
  total = fromIntegral (sum counts) :: Double
  term obs pct =
   let expected = total * pct / 100
       o = fromIntegral obs
   in (o - expected) ^ (2 :: Int) / expected

-- try shifts 0 to 25
crackCaesar :: String -> [(Int, Double, String)]
crackCaesar ct =
 sortOn (\(_, score, _) -> score)
  [ (n, chiSquared plain, plain)
  | n <- [0 .. 25]
  , let plain = caesar (negate n) ct ]

-- pattern matching on argument list
parseArgs :: [String] -> Maybe Command
parseArgs ["crack", text] = Just (CrackCmd text)
parseArgs [m, c, key, text] = do
 mode <- parseMode m
 cipher <- parseCipher c
 validKey cipher key
 Just (Run mode cipher key text)
parseArgs _ = Nothing

parseMode :: String -> Maybe Mode
parseMode "encrypt" = Just Encrypt
parseMode "decrypt" = Just Decrypt
parseMode _ = Nothing

parseCipher :: String -> Maybe Cipher
parseCipher "caesar" = Just Caesar
parseCipher "vigenere" = Just Vigenere
parseCipher _ = Nothing

-- check suitable key for chosen cipher
validKey :: Cipher -> String -> Maybe ()
validKey Caesar key = (readMaybe key :: Maybe Int) >> Just ()
validKey Vigenere key
 | not (null key) && all isAlpha key = Just ()
 | otherwise = Nothing

-- run command
execute :: Command -> [String]
execute (CrackCmd text) =
 [ "shift " ++ show n ++ " (score " ++ show (round score :: Int) ++  "): " ++ plain
 | (n, score, plain) <- take 3 (crackCaesar text) ]
execute (Run mode cipher key text) =
 case (cipher, mode) of
  (Caesar, Encrypt) -> [caesar shiftAmt text]
  (Caesar, Decrypt) -> [caesar (negate shiftAmt) text]
  (Vigenere, Encrypt) -> [vigenere key text]
  (Vigenere, Decrypt) -> [unvigenere key text]
  (_, Crack) -> []
 where
  shiftAmt = read key :: Int

usage :: String
usage = unlines
 [ "Usage:"
 , " encrypt|decrypt caesar <shift> <text>"
 , " encrypt|decrypt vigenere <key> <text>"
 , " crack <text>" ]

main :: IO ()
main = do
 args <- getArgs
 case parseArgs args of
  Nothing -> putStr usage
  Just cmd -> mapM_ putStrLn (execute cmd)
