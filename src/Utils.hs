module Utils where

import Data.Maybe (fromJust)
import Data.List (unfoldr)

type Solver = String -> (String, String)

find' :: (Eq a) => [(a, b)] -> a -> b
find' l c = fromJust (lookup c l)

both :: (a -> b) -> (a, a) -> (b, b)
both f (l, r) = (f l, f r)

show' :: (Show a) => (a, a) -> (String, String)
show' = both show

chunksOf :: Int -> [a] -> [[a]]
chunksOf n = unfoldr step
  where
    step [] = Nothing
    step xs = Just (splitAt n xs)
