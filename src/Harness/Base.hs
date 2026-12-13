
module Harness.Base (Puzzle(..)) where

data Puzzle = AOC
  { aocYear :: Integer
  , aocDay :: Int
  }
  deriving (Eq, Ord)

instance Show Puzzle where
  show (AOC year day) = "AOC year " <> show year <> ", day " <> show day
