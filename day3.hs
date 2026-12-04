module Main where

import Data.List (nub, sort)
import Data.Map (Map)
import qualified Data.Map as M

type Maps = Map (Int, Int) ()

type Pos = (Int, Int)

main :: IO ()
main = do
  maps <- create_map . lines <$> readFile "input1"
  print $ length $ filter (all (`M.member` maps) . uncurry find_square) (find_cands maps)
  print $ length $ nub $ map sort $ filter (all (`M.member` maps)) (map (uncurry square_from_diag) (find_cands2 maps))

find_cands :: Maps -> [(Pos, Pos)]
find_cands m = [((x, y), (sx, sy)) | (x, y) <- M.keys m, (sx, sy) <- M.keys m, sx > x && y == sy]

find_cands2 :: Maps -> [(Pos, Pos)]
find_cands2 m = [((fx, fy), (sx, sy)) | (fx, fy) <- M.keys m, (sx, sy) <- M.keys m, (fx, fy) /= (sx, sy)]

find_square :: Pos -> Pos -> [Pos]
find_square (fx, fy) (sx, sy) = [(fx, fy), (sx, sy), (fx, fy + sx - fx), (sx, fy + sx - fx)]

find_square2 :: Pos -> Pos -> [Pos]
find_square2 (fx, fy) (sx, sy) =
  let rx = sy - fy
      ry = fx - sx
   in [(fx, fy), (sx, sy), (sx + rx, sy + ry), (fx + rx, fy + ry)]

create_map :: [String] -> Maps
create_map input = M.fromList [((x, y), ()) | (x, s) <- zip [0 ..] input, (y, c) <- zip [0 ..] s, c == '#']
