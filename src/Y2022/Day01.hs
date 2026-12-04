module Y2022.Day01
  ( tasks
  ) where

import           AOC
import           Utils

parser :: Parser Text [[Int]]
parser = lineGroupsP &** traverseP integerP

part1 :: [[Int]] -> Int
part1 = sum . maximumOn sum

part2 :: [[Int]] -> Int
part2 = sum . join . take 3 . sortOn (negate . sum)

tasks =
  Tasks
    (AOC 2022 1)
    [ run parser part1 [ex scraper 24000, part 1]
    , run parser part2 [ex scraper 45000, part 2]
    ]
  where
    scraper = CodeBlock 0
