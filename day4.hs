module Main where

import Data.Function (on)
import Data.List (groupBy, nub, sortOn)

main :: IO ()
main = do
  input <- readFile "input1"
  print $ sum . map barcode . lines $ input
  print $ barcode $ filter (/= '\n') input

barcode :: String -> Int
barcode s = let nums = zipWith const [1 ..] s in snd . head . filter fst $ zip (map (success s) nums) [1 ..]

good :: String -> String -> Bool
good _ [] = True
good (x : xs) (y : ys) = (x == y || y == '?') && good xs ys
good _ _ = error "impossible"

build :: [(Int, Char)] -> String
build pairs = concatMap (fix . map snd) $ groupBy ((==) `on` fst) $ sortOn fst pairs

fix :: [Char] -> [Char]
fix xs = let ys = nub (filter (/= '?') xs) in if length ys == 1 then ys else ['?']

success :: String -> Int -> Bool
success s i = let modded = zipWith (\v c -> (mod v i, c)) [0 ..] s in good (cycle (build modded)) s