module Main where

import Data.List (sort, sortBy)
import Data.List.Split (splitWhen, splitOn)
import Debug.Trace (traceShow)
import Data.Ord (Ordering, comparing)

start = "roygbvroygbvroygbvroygbvroygbvroygbvroygbvroygbv"
waypoints = drop 1 start ++ cycle start

main :: IO ()
main = do 
	input <- filter (/= '\n') <$> readFile "input1"
	print $ go waypoints $ p1 input
	print $ go waypoints $ p2 input

go :: String -> String -> Integer
go _ [] = 0
go (x:xs) (y:ys) = 1 + go xs (if x == y then ys else y:ys)

val :: Char -> Integer
val 'r' = 0
val 'v' = 1
val 'b' = 2
val 'y' = 4
val 'o' = 5
val 'g' = 3
val _ = error "impossible"

p1 :: String -> String
p1 = id

p2 :: String -> String
p2 = sortBy $ comparing val

