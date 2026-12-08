{- HLINT ignore "Use camelCase" -}

module Main where

import Control.Monad (forM)
import Data.List (nub)
import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromJust)
import Data.SBV (AlgReal, EqSymbolic ((.==)), Modelable (getModelValue), SBool, SReal, SatResult, sAnd, sReal, sat, (.&&))

data Found
  = At String Int Int
  | From String Int Int String
  | Between String String String

my_read :: String -> Int
my_read ('+' : s) = read s
my_read ('-' : s) = negate $ read s
my_read _ = error "impossible"

parse :: String -> Found
parse s = case splitOn " " s of
  [n, _, "at", pos] -> let [x, y] = map read $ splitOn "," pos in At n x y
  [n, _, "between", a, _, b] -> Between n a b
  [n, _, diff, _, m] -> let [dx, dy] = map my_read $ splitOn "," diff in From n dx dy m
  _ -> error "impossible"

vars :: Found -> [String]
vars (At n _ _) = [n]
vars (From n _ _ m) = [n, m]
vars (Between n a b) = [n, a, b]

build_model :: [Found] -> IO SatResult
build_model fs = sat $ do
  mapping <- forM (nub (concatMap vars fs)) $ \var -> do
    x <- sReal (var ++ "_x")
    y <- sReal (var ++ "_y")
    return (var, (x, y))
  return $ sAnd $ map (create_rule (M.fromList mapping)) fs

main :: IO ()
main = do
  fs <- map parse . lines <$> readFile "input1"
  model <- build_model fs
  print $ map (fromJust . (flip getModelValue model :: String -> Maybe AlgReal)) ["SHOVEL_x", "SHOVEL_y"]
  print $ map (fromJust . (flip getModelValue model :: String -> Maybe AlgReal)) ["X_x", "X_y"]

create_rule :: Map String (SReal, SReal) -> Found -> SBool
create_rule mapping rule = case rule of
  At n x y ->
    let (nx, ny) = mapping M.! n
     in nx .== fromIntegral x .&& ny .== fromIntegral y
  From n dx dy m ->
    let (nx, ny) = mapping M.! n
        (mx, my) = mapping M.! m
     in nx .== mx + fromIntegral dx .&& ny .== my + fromIntegral dy
  Between n a b ->
    let (nx, ny) = mapping M.! n
        (ax, ay) = mapping M.! a
        (bx, by) = mapping M.! b
     in 2 * nx .== ax + bx .&& 2 * ny .== ay + by