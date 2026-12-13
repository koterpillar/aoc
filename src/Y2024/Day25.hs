module Y2024.Day25 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Grid
import Harness
import Utils

type Grid = Grid2 ()

parser :: Parser Text [Grid]
parser = lineGroupsP &** (pureP Text.unlines &* dotGridP)

part1 :: [Grid] -> Int
part1 gs =
  length $ do
    g1 : r <- tails gs
    g2 <- r
    guard $ Map.disjoint g1 g2

tasks = Tasks (AOC 2024 25) [run parser part1 [ex (CodeBlock 0) 3, part 1]]
