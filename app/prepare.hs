module Main where

import Data.Char (isAlpha, isAscii)
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

{-

-}

main :: IO ()
main = do
  contents <- readFile "enwiki-2023-04-13.txt"
  let lns = lines contents
      entropyMap = wordCount lns -- wordCount handles all the functions by calling them within it so we get map here
      outputLines = [w ++ " " ++ show e | (w, e) <- M.toAscList entropyMap] -- making Map into a list so we can print it
  writeFile "entropy.txt" (unlines outputLines)
  putStrLn "done"

wordCount :: [String] -> Map String Double
wordCount ls = entropyCalc . M.filter (>= 50) $ M.unionsWith (+) (concatMap processLine ls) -- adding lines and filtering out words with less than 50 occurences

processLine :: String -> [Map String Int]
processLine l =
  let [word, count] = words l
      n = read count :: Int
   in if all isAscii word -- check if ascii
        then [M.singleton (filter isAlpha w) n | w <- splitOn "-" word, not (null (filter isAlpha w))] -- split on hyphens if necessary
        else []

entropyCalc :: Map String Int -> Map String Double
entropyCalc counts =
  let total = fromIntegral (M.foldl' (+) 0 counts)
   in M.map (\c -> -logBase 2 (fromIntegral c / total)) counts -- doing the log entropy calculations
