module Main where

import Data.List (sort, sortBy)
import Data.List.Split (splitWhen)
import Data.Ord (comparing)

p1 :: Foldable t => t a -> t a -> Ordering
p1 = comparing (negate . length)

p2 :: Foldable t => t a -> t a -> Ordering
p2 = comparing length

main :: IO ()
main = do 
	nums <-  sort . (\xs -> xs ++ xs) .  map (read :: String -> Integer) . lines <$> readFile "input1"
	print $ product $ map head $ take 3 $ sortBy p2 $ map (map fst) $ splitWhen (uncurry (/=)) $ zip nums (tail nums)	




