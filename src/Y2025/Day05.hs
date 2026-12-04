module Y2025.Day05
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import qualified Ranges
import           Utils

type Input = (Ranges.Ranges, [Int])

parser :: Parser Text Input
parser =
  tsplitP "\n\n"
    &* (fmap mkRanges (linesP &** (tsplitP "-" &* ap2P (,) integerP integerP))
          &+ (linesP &** integerP))

mkRanges :: [(Int, Int)] -> Ranges.Ranges
mkRanges = Ranges.fromList . map (second succ)

part1 :: Input -> Int
part1 (rs, is) = countIf (flip Ranges.member rs) is

part2 :: Input -> Int
part2 = Ranges.length . fst

tasks =
  Tasks
    (AOC 2025 5)
    [ run parser part1 [ex scraper 3, part 1]
    , run parser part2 [ex scraper 14, part 2]
    ]
  where
    scraper = CodeBlock 0
