module Utils.Numeric where

import           Data.List
import           Data.Tuple

toDigits :: Int -> [Int]
toDigits = toDigitsBase 10

toDigitsBase :: Int -> Int -> [Int]
toDigitsBase base n
  | n < 0 = error "Negative number"
  | n == 0 = [0]
  | otherwise =
    reverse
      $ unfoldr
          (\x ->
             if x == 0
               then Nothing
               else Just $ swap (x `divMod` base))
          n

fromDigits :: [Int] -> Int
fromDigits = fromDigitsBase 10

fromDigitsBase :: Int -> [Int] -> Int
fromDigitsBase base = foldl' (\acc d -> acc * base + d) 0
