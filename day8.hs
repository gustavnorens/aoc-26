{- HLINT ignore "Use camelCase" -}

module Main where

import Data.Maybe (fromJust)

seed :: String
seed = "thbdfwsv"

main :: IO ()
main = do
  print $ map ((!!) seed . fromJust . recurse 8) [1458 .. 1458 + 15]
  print $ map ((!!) seed . fromJust . recurse 8) [1458 + 100000000000000 .. 1458 + 100000000000000 + 15]

recurse :: Int -> Int -> Maybe Int
recurse len pos =
  if pos <= len
    then return (pos - 1)
    else do
      low <- find_range_low len pos
      root <- find_root len pos
      recurse len (2 * root - 1 - (pos - low))

find_range_low :: Int -> Int -> Maybe Int
find_range_low len pos = do
  r <- find_root len pos
  return $ len + r * (r - 1) `div` 2 + 1

find_root :: Int -> Int -> Maybe Int
find_root len pos = do
  (r1, r2) <- solve (fromIntegral (2 * (pos - len)))
  return $ if r1 >= 0 then ceiling r1 else ceiling r2

solve :: Double -> Maybe (Double, Double)
solve c = if to_sqrt < 0 then Nothing else Just (r1, r2)
  where
    to_sqrt = 1 + 4 * c
    sqrted = sqrt to_sqrt
    r1 = (-1.0 + sqrted) / 2.0
    r2 = (-1.0 - sqrted) / 2.0