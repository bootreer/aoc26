module Day02 (solve) where

import Data.List (sort)
import Utils (Solver, find', show')

solve :: Solver
solve input =
  let cleaned = map (find' indices) (lines input !! 0)
   in show' (part1 cleaned, part2 cleaned)

indices :: [(Char, Int)]
indices = zip "oygbvr" [1 ..]

distance :: Int -> Int -> Int
distance curr next =
  if curr == next then 6 else (next - curr) `mod` 6

part1 :: [Int] -> Int
part1 xs = sum (zipWith distance (6 : xs) xs)

part2 :: [Int] -> Int
part2 = part1 . reverse . sort . (map (\x -> if x == 0 then 6 else x))
