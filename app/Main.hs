module Main (main) where

import Data.List ((!?))
import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified
import Day05 qualified
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Utils (Solver)

main :: IO ()
main = do
  args <- getArgs
  case pick args of
    Left err -> die err
    Right (day, solve) -> do
      input <- readFile (printf "inputs/day%02d.txt" day)
      let (p1, p2) = solve input
      putStrLn ("Part 1: " ++ p1)
      putStrLn ("Part 2: " ++ p2)

days :: [(Int, Solver)]
days =
  [ (1, Day01.solve),
    (2, Day02.solve),
    (3, Day03.solve),
    (4, Day04.solve),
    (5, Day05.solve)
  ]

pick :: [String] -> Either String (Int, Solver)
pick args =
  case args !? 0 >>= readMaybe of
    Nothing -> Left "usage: aoc DAY"
    Just (day :: Int) ->
      case lookup day days of
        Just solve -> Right (day, solve)
        Nothing -> Left (printf "unknown day %d" day)
