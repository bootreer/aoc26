module Day04 (solve) where

import Control.Monad (foldM, zipWithM)
import Data.Maybe (isJust)
import Utils (Solver, chunksOf, show')

solve :: Solver
solve input =
  let ls = lines input
   in show' (part1 ls, part2 ls)

merge :: Char -> Char -> Maybe Char
merge '?' r = Just r
merge l '?' = Just l
merge l r
  | l == r = Just l
  | otherwise = Nothing

part1 :: [String] -> Int
part1 input = sum (map smallest input)
  where
    smallest line = until (ok line) (+ 1) 1
    ok line n =
      case chunksOf n line of
        [] -> True
        hd : tl -> isJust (foldM (zipWithM merge) hd tl)

part2 :: [String] -> Int
part2 input = part1 [concat input]
