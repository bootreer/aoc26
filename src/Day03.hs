module Day03 (solve) where

import Data.List (elemIndices, tails)
import Data.Set (Set)
import Data.Set qualified as Set
import Utils (Solver, show')

type Point = (Int, Int)

solve :: Solver
solve input =
  let input' = lines input
   in show' (part1 (toSparse input'), (part2 input'))

toSparse :: [String] -> [[Int]]
toSparse = map (elemIndices '#')

pairs :: [a] -> [(a, a)]
pairs xs = [(x, y) | (x : ys) <- tails xs, y <- ys]

part1 :: [[Int]] -> Int
part1 rows = go (zip [0 ..] rows) Set.empty
  where
    go [] _ = 0
    go ((i, hd) : tl) wants =
      let ps = pairs hd
          found = length (filter (`Set.member` wants) [(i, p) | p <- ps])
          next = [(i + (r - l), (l, r)) | (l, r) <- ps]
       in found + go tl (Set.union (Set.fromList next) wants)

toSet :: [String] -> Set Point
toSet grid =
  Set.fromList
    [ (r, c)
    | (r, row) <- zip [0 ..] grid,
      (c, ch) <- zip [0 ..] row,
      ch == '#'
    ]

turn :: Point -> Point
turn (x, y) = (y, -x)

diff :: Point -> Point -> Point
diff (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

add :: Point -> Point -> Point
add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

part2 :: [String] -> Int
part2 rows =
  let points = toSet rows
   in Set.size
        ( Set.fromList
            [ Set.fromList [l, r, l', r']
            | (l, r) <- pairs (Set.toList points),
              let v = turn (diff r l),
              let l' = add l v,
              let r' = add r v,
              all (`Set.member` points) [l', r']
            ]
        )
