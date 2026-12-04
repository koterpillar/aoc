module Y2021.Day01
  ( tasks
  ) where

import           AOC
import           Utils

part1 = countTrue . zipWithTail (<)

chunks n as = do
  t <- tails as
  let chunk = take n t
  guard $ length chunk == n
  pure chunk

slidingSum n = map sum . chunks n

part2 = countTrue . zipWithTail (<) . slidingSum 3

tasks =
  Tasks
    (AOC 2021 1)
    [ run parser part1 [ex scraper 7, part 1]
    , run parser part2 [ex scraper 5, part 2]
    ]
  where
    parser = linesP &** integerP
    scraper = CodeBlock 0
