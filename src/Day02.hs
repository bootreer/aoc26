module Day02 (solve) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Utils (Solver, find', rotate)

solve :: Solver
solve input =
  let cleaned = map (find' indices) (lines input !! 0)
   in (show (part1 cleaned), show (part2 cleaned))

indices :: [(Char, Int)]
indices = zip "roygbv" [0 ..]

distance :: Int -> Int -> Int
distance curr next =
  if curr == next then 6 else (next - curr) `mod` 6

part1 :: [Int] -> Int
part1 xs = sum (zipWith distance (0:xs) xs)

searchPattern :: Int -> [Int]
searchPattern k = rotate k [0 .. 5]

part2Helper :: Map.Map Int Int -> Int -> [Int]
part2Helper freq curr =
  let patt = map (\x -> (curr + x) `mod` 6) [0, 5, 4, 3, 2, 1]
   in case find (\x -> Map.member x freq) patt of
        Just next ->
          let freq' = Map.update (\n -> if n > 1 then Just (n - 1) else Nothing) next freq
           in (next : part2Helper freq' next)
        Nothing -> []

part2 :: [Int] -> Int
part2 input =
  let freq = Map.fromListWith (+) [(c, 1) | c <- input] in part1 (part2Helper freq 0)
