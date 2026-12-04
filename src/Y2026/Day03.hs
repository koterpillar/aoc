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

part1 = length . squares True

part2 = length . squares False

squares aligned m = do
  p1 <- Map.keys m
  p2 <- Map.keys m
  guard $ p2 /= p1
  let d = pointMinus p2 p1
  guard
    $ pX d >= 0
        && if aligned
             then pY d == 0
             else pY d < 0
  let d' = pointRotateRight d
  let p3 = pointPlus p1 d'
  guard $ Map.member p3 m
  let p4 = pointPlus p2 d'
  guard $ Map.member p4 m
  pure [p1, p2, p3, p4]

tasks =
  Tasks
    (AOC 2026 3)
    [ run parser part1 [ex (CodeBlock 8) 5, part 1]
    , run
        parser
        part2
        [ ex (CodeBlock 11) 1
        , ex (CodeBlock 12) 1
        , ex (CodeBlock 13) 1
        , ex (CodeBlock 14) 6
        , ex (CodeBlock 15) 6
        , ex (CodeBlock 16) 5
        , ex (CodeBlock 17) 196
        , part 2
        ]
    ]
