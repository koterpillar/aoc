module Y2026.Day01
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text
import           Data.Ord  (Down (..))

import           AOC
import           Utils

parser :: Parser Text [Int]
parser = linesP &** integerP

part :: Ord a => (Int -> a) -> [Int] -> Int
part f = product . take 3 . map fst . sortOn (f . snd) . Map.toList . mapFromListCount

part1 :: [Int] -> Int
part1 = part Down

part2 :: [Int] -> Int
part2 = part id

tasks =
  Tasks
    (AOC 2026 1)
    (CodeBlock 0)
    parser
    [ task part1 186276 & taskPart 1
    , task part2 193050 & taskPart 2
    ]
