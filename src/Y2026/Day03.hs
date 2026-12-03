module Y2026.Day03
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

parser :: Parser Text (Grid2 ())
parser = charGridP

part1 = Set.size . traceShowId . squares True

part2 = Set.size . squares False

squares aligned m =
  Set.fromList $ do
    p1 <- Map.keys m
    p2 <- Map.keys m
    guard $ p2 /= p1
    let d = pointMinus p2 p1
    when aligned $ guard $ pY d == 0
    let d' = pointRotateRight d
    let p3 = pointPlus p1 d'
    guard $ Map.member p3 m
    let p4 = pointPlus p2 d'
    guard $ Map.member p4 m
    pure $ Set.fromList [p1, p2, p3, p4]

tasks =
  Tasks
    (AOC 2026 3)
    (CodeBlock 8)
    parser
    [ task part1 5 & taskPart 1
    , task part2 1 & taskScraper (CodeBlock 11)
    , task part2 1 & taskScraper (CodeBlock 12)
    , task part2 1 & taskScraper (CodeBlock 13)
    , task part2 6 & taskScraper (CodeBlock 14)
    , task part2 6 & taskScraper (CodeBlock 15)
    , task part2 5 & taskScraper (CodeBlock 16)
    , task part2 196 & taskScraper (CodeBlock 17) & taskPart 2
    ]
