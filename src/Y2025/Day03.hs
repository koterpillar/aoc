module Y2025.Day03 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Harness
import Utils

parser :: Parser Text [[Int]]
parser = linesP &** charactersP &** (pureP Text.singleton &* integerP)

findBatt :: Int -> [Int] -> [Int]
findBatt 0 _ = []
findBatt n xs = md : findBatt (pred n) rest
 where
  md = maximum $ dropEnd (pred n) xs
  rest = drop 1 $ dropWhile (/= md) xs

go :: Int -> [[Int]] -> Int
go n = sum . map (fromDigits . findBatt n)

part1 = go 2

part2 = go 12

tasks =
  Tasks
    (AOC 2025 3)
    [ run parser part1 [ex scraper 357, part 1]
    , run parser part2 [ex scraper 3121910778619, part 2]
    ]
 where
  scraper = CodeBlock 0
