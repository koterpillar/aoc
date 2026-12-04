module Y2024.Day19
  ( tasks
  ) where

import qualified Data.Text as Text

import           AOC
import           Memo
import           Utils

type Input = ([Text], [Text])

parser :: Parser Text Input
parser = tsplitP "\n\n" &* (tsplitP ", " &+ linesP)

allCreates :: [Text] -> Text -> Int
allCreates towels pattern = stateMemo go ($ pattern)
  where
    go _ ""  = pure 1
    go rgo p = fmap sum $ traverse rgo $ mapMaybe (`Text.stripPrefix` p) towels

mapTowels :: [Text] -> [Text] -> [Int]
mapTowels = map . allCreates

part1 :: Input -> Int
part1 = uncurry $ countIf (/= 0) .: mapTowels

part2 :: Input -> Int
part2 = uncurry $ sum .: mapTowels

tasks =
  Tasks
    (AOC 2024 19)
    [ run parser part1 [ex scraper 6, part 1]
    , run parser part2 [ex scraper 16, part 2]
    ]
  where
    scraper = CodeBlock 0
