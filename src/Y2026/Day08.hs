module Y2026.Day08
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

type Input = (Text, Int, Int)

parser :: Parser Text Input
parser =
  (linesP &** tsplitP ": " &* (idP &+ idP) &* pureP snd)
    &* ap3P (,,) idP integerP integerP

stepSize :: Text -> Int -> Int
stepSize seed i = Text.length seed + i * succ i `div` 2

findStep :: Text -> Int -> Int
findStep seed n =
  fromJustE "findStep" $ listToMaybe [i | i <- [0 ..], stepSize seed i >= n]

findPassword :: Int -> Input -> Text
findPassword offset (seed, pstart, plength) =
  Text.pack [digit n | n <- take plength [pstart + offset ..]]
  where
    ls = Text.length seed
    digit :: Int -> Char
    digit n =
      if s == 0
        then Text.index seed (n - 1)
        else digit n'
      where
        s = findStep seed n
        o = stepSize seed s
        n' = o - n + s

part1 = findPassword 0

offset :: Int
offset = 100000000000000

tasks =
  Tasks
    (AOC 2026 8)
    [ run_ (findStep "abcde") [given 6 1, given 7 2, given 8 2, given 9 3]
    , run parser (findPassword 0) [ex (CodeBlock 0) "dceacbed", part 1]
    , run parser (findPassword offset) [ex (CodeBlock 0) "edebcaac", part 2]
    ]
