module Y2021.Day07
  ( tasks
  ) where

import           AOC
import           Utils

type Crabs = [Int]

-- | Group items in the list by their position
groupPositions :: [Int] -> [Int]
groupPositions = go 0 . mapToList . mapFromListCount
  where
    go _ [] = []
    go n rest@((n', x):xs)
      | n == n' = x : go (n + 1) xs
      | otherwise = 0 : go (n + 1) rest

crabsP :: Parser Text Crabs
crabsP = groupPositions <$> integersP ","

part1 :: Crabs -> Int
part1 = minimum . fuelOptions id

fuelOptions :: (Int -> Int) -> Crabs -> [Int]
fuelOptions consumption = go []
  where
    go :: Crabs -> Crabs -> [Int]
    go _ []          = []
    go cttl (c:cttr) = fuel2 1 cttl + fuel2 1 cttr : go (c : cttl) cttr
    fuel2 _ []            = 0
    fuel2 distance (c:cs) = c * consumption distance + fuel2 (distance + 1) cs

fuelConsumption2 :: Int -> Int
fuelConsumption2 distance = distance * (distance + 1) `div` 2

part2 :: Crabs -> Int
part2 = minimum . fuelOptions fuelConsumption2

tasks =
  Tasks
    (AOC 2021 7)
    [ run_ groupPositions [given [0, 2, 0] [2, 0, 1]]
    , run_ fuelConsumption2 [given 1 1, given 4 (1 + 2 + 3 + 4)]
    , run crabsP part1 [ex scraper 37, part 1]
    , run crabsP part2 [ex scraper 168, part 2]
    ]
  where
    scraper = LastCodeBlock
