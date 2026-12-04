module Y2026.Day01
  ( tasks
  ) where

import qualified Data.Map  as Map
import           Data.Ord  (Down (..))
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

parser :: Parser Text [Int]
parser = linesP &** integerP

go :: Ord a => (Int -> a) -> [Int] -> Int
go f =
  product . take 3 . map fst . sortOn (f . snd) . Map.toList . mapFromListCount

part1 :: [Int] -> Int
part1 = go Down

part2 :: [Int] -> Int
part2 = go id

tasks =
  Tasks
    (AOC 2026 1)
    [ run parser part1 [ex scraper 186276, part 1]
    , run parser part2 [ex scraper 193050, part 2]
    ]
  where
    scraper = CodeBlock 0
