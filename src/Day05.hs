module Day05 where

import Control.Monad (replicateM)
import Data.List (nub)
import Data.Set (fromList, toList, union)
import Utils (Solver, show')

data Button = Num Int | Mul Int | Div Int | Swap Int Int | Oct | Bksp
  deriving (Show, Eq)

solve :: Solver
solve input =
  let buttons = map (toButton) (words input)
   in show' (part1 buttons, part2 buttons)

example :: [Button]
example = map toButton (words "[9] [*9] [/2] [1->9] [oct] [bksp]")

toButton :: String -> Button
toButton s = case filter (`notElem` "[]") s of
  "oct" -> Oct
  "bksp" -> Bksp
  '*' : n -> Mul (read n)
  '/' : n -> Div (read n)
  inner
    | '-' `elem` inner ->
        let (from, rest) = break (== '-') inner
         in Swap (read from) (read (drop 2 rest))
    | otherwise -> Num (read inner)

swapDigits :: Int -> Int -> Int -> Int
swapDigits from to n =
  d'
    + if rest /= 0 then 10 * swapDigits from to rest else 0
  where
    (rest, d) = n `divMod` 10
    d' = if d == from then to else d

toOct :: Int -> Int
toOct n
  | n == 0 = 0
  | otherwise = d + 10 * toOct rest
  where
    (rest, d) = n `divMod` 8

run :: [Button] -> Int
run bs =
  go 0 bs
  where
    go s [] = s
    go i (hd : tl) = case hd of
      Num j -> go (i * 10 + j) tl
      Mul j -> go (i * j) tl
      Div j -> go (i `div` j) tl
      Swap from to -> go (swapDigits from to i) tl
      Oct -> go (toOct i) tl
      Bksp -> go (i `div` 10) tl

part1 :: [Button] -> Int
part1 buttons = sum (nub [run p | p <- concatMap (`replicateM` buttons) [0 .. 3], length p <= 3])

part2 :: [Button] -> Int
part2 buttons = go start
  where
    start = fromList ([run [b] | b <- buttons])
    go bs
      | bs == union bs next = sum bs
      | otherwise = go next
      where
        next = fromList ([res | b <- buttons, v <- toList bs, let res = run [Num v, b], res < 10000])
