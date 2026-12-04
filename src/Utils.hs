module Utils where

import Data.Maybe (fromJust)

type Solver = String -> (String, String)

find' :: (Eq a) => [(a, b)] -> a -> b
find' l c = fromJust (lookup c l)
