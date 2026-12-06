{- HLINT ignore "Use camelCase" -}
module Main where

import Data.List (nub)
import Data.List.Split (splitOn)
import Data.Set (Set)
import qualified Data.Set as S
import Numeric (showOct)

main :: IO ()
main = do
  rows <- map (drop 1 . reverse . drop 1 . reverse) . splitOn " " <$> readFile "input1"
  print $ sum $ filter (< 10000) $ nub [foldl apply 0 [a, b, c] | a <- rows, b <- rows, c <- rows]
  print $ sum $ S.toList $ reachable (map (flip apply) rows) 0

reachable :: [Integer -> Integer] -> Integer -> Set Integer
reachable fs i = go [i] S.empty
  where
    go :: [Integer] -> Set Integer -> Set Integer
    go [] s = s
    go (x : xs) s = if (x > 9999) || S.member x s then go xs s else go (map (\f -> f x) fs ++ xs) (S.insert x s)

octal :: Integer -> Integer
octal n = read $ showOct n ""

apply :: Integer -> String -> Integer
apply i "bksp" = if length (show i) == 1 then 0 else read $ reverse . drop 1 . reverse $ show i
apply i ('*' : s) = read s * i
apply i ('/' : s) = i `div` read s
apply i "oct" = octal i
apply i s = read $ if '>' `elem` s then let (l, r) = (head s, last s) in map (\c -> if c == l then r else c) (show i) else show i ++ s