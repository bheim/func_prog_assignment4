module Main where

import Data.Array (Array, (!))
import qualified Data.Array as A
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)

{-
Step 1: Build map from entropy text file
Step 2: Build prefixes function to determine words that can be made in remaining string
Step 3: Use DP strategy from Kurtz to determine minimum entropy sequence
Step 4: start from 0 in array and keep adding word length to get next word in min entropy sequence
-}

main :: IO ()
main = do
  msg <- readFile "ishmael.dec"
  entropy <- readFile "entropy.txt"
  let m = filter (/= '\n') msg
      emap = buildMap (lines entropy) -- build out map
      (_, wordArr) = segment m emap -- segment will get us wordarr (minimized)
      ws = extractWords wordArr -- builds out words
  putStrLn (unlines (lineLength 60 ws)) -- simply cuts lines at 60 chars long

buildMap :: [String] -> Map String Double
buildMap ls = M.fromAscList (map processLine ls)

processLine :: String -> (String, Double)
processLine l =
  let [word, count] = words l -- pull word and count from the entropy.txt file
   in (word, read count)

prefixes :: String -> Int -> Map String Double -> [(String, Double)]
prefixes msg i dict =
  check 1 -- we start at 1 and we will slowly build this up for longer strings
  where
    remaining = drop i msg
    check len
      | len > length remaining = [] -- if string length is longer than what we have left
      | otherwise =
          let word = take len remaining
              found = case M.lookup word dict of
                Just e -> [(word, e)] -- if word exists, we add it to dictionary with its entropy
                Nothing -> []
              keepGoing = any (\k -> take len k == word) (M.keys dict) -- checks if there are still words to get
           in if keepGoing
                then found ++ check (len + 1) -- if still words, we increment and look for next ones
                else found

segment :: String -> Map String Double -> (Array Int Double, Array Int String)
segment s mp =
  let n = length s
      bestAt i =
        let candidates = prefixes s i mp -- get possible prefixes
         in minimumBy
              (comparing fst) -- looking at first element
              [(e + entropyArr ! (i + length w), w) | (w, e) <- candidates] -- getting entropy values for candidates
      assocs = [(i, bestAt i) | i <- [0 .. n - 1]] -- build out list to store best results for each index
      entropyArr = A.array (0, n) ((n, 0.0) : [(i, fst b) | (i, b) <- assocs]) -- array that stores entropy values
      wordArr = A.array (0, n - 1) [(i, snd b) | (i, b) <- assocs] -- array that stores corresponding words
   in (entropyArr, wordArr)

extractWords :: Array Int String -> [String]
extractWords ws = go 0 -- basically, we start at 0 and take words until we're done
  where
    (_, n) = A.bounds ws
    go i
      | i > n = []
      | otherwise = ws ! i : go (i + length (ws ! i))

lineLength :: Int -> [String] -> [String]
lineLength _ [] = []
lineLength i (w : ws) = go w ws
  where
    go line [] = [line]
    go line (w : ws)
      | length line + 1 + length w <= i = go (line ++ " " ++ w) ws
      | otherwise = line : go w ws