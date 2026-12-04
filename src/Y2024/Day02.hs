module Y2024.Day02
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

parser :: Parser Text [[Int]]
parser = linesP &** integersSpaceP

part1 = countIf $ isSafeRev False

part2 = countIf $ isSafeRev True

isSafeRev damp x = isSafe1 damp x || isSafe1 damp (reverse x)

isSafe1 False = isSafe
isSafe1 True  = any (isSafe . snd) . picks

isSafe = all (uncurry safeStep) . zipTail

safeStep x1 x2 = x1 > x2 && x1 <= x2 + 3

tasks =
  Tasks
    (AOC 2024 2)
    [ run parser part1 [ex scraper 2, part 1]
    , run parser part2 [ex scraper 4, part 2]
    ]
  where
    scraper = CodeBlock 0
