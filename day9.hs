{- HLINT ignore "Use camelCase" -}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Main where

import Data.Function (on)
import Data.List (groupBy, minimumBy)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Ord (comparing)
import qualified Data.Set as S

type Pos = (Int, Int)

enumerate :: [String] -> [((Int, Int), Char)]
enumerate ss = [((i, j), c) | (i, line) <- zip [0 ..] ss, (j, c) <- zip [0 ..] line]

unenumerate :: [((Int, Int), Char)] -> [String]
unenumerate = map (map snd) . groupBy ((==) `on` (fst . fst))

main :: IO ()
main = do
  m <- M.fromList . enumerate . lines <$> readFile "input1"
  let p1_m = head $ p1 m
  print $ sum . map (uncurry cost) $ M.toList p1_m
  print $ sum . map (uncurry cost) $ M.toList $ head $ p2 p1_m

cost_c :: Char -> Integer
cost_c '|' = 2
cost_c '-' = 3
cost_c 'F' = 5
cost_c '7' = 7
cost_c 'L' = 11
cost_c 'J' = 13
cost_c _ = 0

cost :: Pos -> Char -> Integer
cost (x, y) c = cost_c c * (1 + fromIntegral x + 1000 * fromIntegral y)

neigh :: [Pos]
neigh = [(-1, 0), (0, 1), (1, 0), (0, -1)]

connects :: Char -> Pos -> Bool
connects c d = elem d $ case c of
  '|' -> [north, south]
  '-' -> [east, west]
  'L' -> [north, east]
  'J' -> [north, west]
  '7' -> [south, west]
  'F' -> [south, east]
  _ -> []
  where
    [north, east, south, west] = neigh

ok_neigh :: Map Pos Char -> Char -> Pos -> Pos -> Bool
ok_neigh m c (x, y) d@(dx, dy) = case M.findWithDefault '#' (x + dx, y + dy) m of
  '.' -> True
  nb -> connects c d == connects nb (-dx, -dy)

ok :: Map Pos Char -> Pos -> Char -> Bool
ok m p c = all (ok_neigh m c p) neigh

valid_loop :: Map Pos Char -> Pos -> Bool
valid_loop m p = go [p] (S.singleton p)
  where
    go [] seen = S.size seen == M.size (M.filter ('#' /=) m)
    go (cur@(x, y) : stack) seen = case [ (x + dx, y + dy)
                                          | d@(dx, dy) <- neigh,
                                            connects (m M.! cur) d,
                                            connects (M.findWithDefault '#' (x + dx, y + dy) m) (-dx, -dy)
                                        ] of
      [a, b] ->
        let new = filter (`S.notMember` seen) [a, b]
         in go (new ++ stack) (foldr S.insert seen new)
      _ -> True

candidates :: Map Pos Char -> Pos -> [Char]
candidates m p = filter (ok m p) "F7LJ|-"

p1 :: Map Pos Char -> [Map Pos Char]
p1 m = case filter ((<= 1) . length . snd) [(p, candidates m p) | (p, '.') <- M.toList m] of
  [] -> [m]
  ((p, cs) : _) -> p1 $ M.insert p (head cs) m

p2 :: Map Pos Char -> [Map Pos Char]
p2 m = case [(p, candidates m p) | (p, '.') <- M.toList m] of
  [] -> [m]
  ps' -> let (p, cs) = minimumBy (comparing $ length . snd) ps' in concatMap (\c -> let m' = M.insert p c m in if valid_loop m' p then p2 m' else []) cs