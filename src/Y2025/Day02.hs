module Y2025.Day02
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

parser :: Parser Text [(Int, Int)]
parser = tsplitP "," &** (tsplitP "-" &* ap2P (,) integerP integerP)

sillyId :: Int -> Bool
sillyId i = even l && s1 == s2
  where
    s = show i
    l = length s
    s1 = take (l `div` 2) s
    s2 = drop (l `div` 2) s

go f = sum . filter f . join . map ((\(a, b) -> [a .. b]))

part1 = go sillyId

sillyId2 :: Int -> Bool
sillyId2 i = any go [1 .. l `div` 2]
  where
    s = show i
    l = length s
    go d = join (replicate (l `div` d) (take d s)) == s

part2 = go sillyId2

tasks =
  Tasks
    (AOC 2025 2)
    [ run parser part1 [ex scraper 1227775554, part 1]
    , run parser part2 [ex scraper 4174379265, part 2]
    ]
  where
    scraper = CodeBlock 0
