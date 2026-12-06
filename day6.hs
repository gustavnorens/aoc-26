{-# LANGUAGE TupleSections #-}
{- HLINT ignore "Use camelCase" -}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Main where

import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as S

parse :: String -> (Int, [Int])
parse s = let [l, r] = splitOn "-" s in (read l, map read (splitOn "," r))

undirect :: M.Map Int [Int] -> M.Map Int [Int]
undirect g = M.foldlWithKey' go g g
  where
    go acc i = foldl (\a j -> M.insertWith (++) j [i] a) acc

main :: IO ()
main = do
  m <- undirect . M.fromList . map parse . lines <$> readFile "input1"
  print $ find m
  print $ solve (manhattan m 1 2026, manhattan m 2 2026, manhattan m 3 2026)

find_edge :: Map Int [Int] -> Map Int [Int]
find_edge m = let keys = [key | (key, val) <- M.toList m, length val == 4] in M.fromList [(key, filter (`elem` keys) val) | (key, val) <- M.toList m, key `elem` keys]

find :: Map Int [Int] -> Int
find m =
  let nm = find_edge m
   in case M.toList nm of
        [(v, _)] -> v
        _ -> find nm

solve :: (Int, Int, Int) -> [(Int, Int)]
solve (x, y, z) = [(i, j) | i <- [-100 .. 100], j <- [-100 .. 100], abs (i - 47) + abs (j - 30) == x && abs (i - 29) + abs (j - 59) == y, abs (i - 56) + abs (j - 35) == z]

manhattan :: Map Int [Int] -> Int -> Int -> Int
manhattan m src dst = bfs (Seq.fromList [(0, src)]) S.empty
  where
    bfs :: Seq (Int, Int) -> Set Int -> Int
    bfs Empty _ = error "test"
    bfs ((c, v) :<| q) seen
      | v == dst = c
      | S.member v seen = bfs q seen
      | otherwise = let Just neigh = M.lookup v m in bfs (q <> Seq.fromList (map (c + 1,) neigh)) (S.insert v seen)