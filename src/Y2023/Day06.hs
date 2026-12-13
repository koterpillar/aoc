module Y2023.Day06 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Harness
import Utils

data Race = Race
  { rTime :: Int
  , rDistance :: Int
  }
  deriving (Eq, Ord, Show)

parser :: Parser Text [Race]
parser =
  uncurry (zipWith Race)
    <$> ((linesP &** wordsP &* pureP tail &** integerP) &* pairP)

waysToWin :: Race -> Int
waysToWin (Race t d) = length $ [hold | hold <- [0 .. t], distance hold t > d]
 where
  distance hold time = hold * (time - hold)

part1 = product . map waysToWin

unkern = read . concatMap show

mergeRaces :: [Race] -> Race
mergeRaces rs = Race (unkern times) (unkern distances)
 where
  times = map rTime rs
  distances = map rDistance rs

part2 = waysToWin . mergeRaces

tasks =
  Tasks
    (AOC 2023 6)
    [ run parser part1 [ex scraper 288, part 1]
    , run parser part2 [ex scraper 71503, part 2]
    ]
 where
  scraper = CodeBlock 0
