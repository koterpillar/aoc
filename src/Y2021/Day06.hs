module Y2021.Day06
  ( tasks
  ) where

import           AOC
import           Utils

type Pond = Map Int Int

pondP :: Parser Text Pond
pondP = mapFromListCount <$> integersP ","

pondStep :: Pond -> Pond
pondStep = mapFromListSum . concatMap step' . mapToList
  where
    step' (timer, count) = [(nt, count) | nt <- step timer]
    step 0 = [6, 8]
    step n = [n - 1]

pondTotal :: Pond -> Int
pondTotal = sum

countAfter :: Int -> Pond -> Int
countAfter days = pondTotal . iterateNL days pondStep

part1 = countAfter 80

part2 = countAfter 256

tasks =
  Tasks
    (AOC 2021 6)
    [ run pondP part1 [ex scraper 5934, part 1]
    , run pondP part2 [ex scraper 26984457539, part 2]
    ]
  where
    scraper = CodeBlock 0
