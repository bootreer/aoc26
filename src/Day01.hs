module Day01 (solve, example) where

import Data.List (group, sort, sortOn)
import Data.Ord (Down (..))
import Utils (Solver, show')

example :: [Int]
example = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

solve :: Solver
solve input =
  let parsed :: [Int] = (map read . lines) input
   in show' (part1 parsed, part2 parsed)

helper :: (Ord a) => ([Int] -> a) -> [Int] -> Int
helper f = foldl' (*) 1 . map (!! 0) . take 3 . sortOn f . group . sort

part1 :: [Int] -> Int
part1 = helper (Down . length)

part2 :: [Int] -> Int
part2 = helper length
