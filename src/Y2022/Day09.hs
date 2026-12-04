module Y2022.Day09
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

type Move = (Direction4, Int)

parser :: Parser Text [Move]
parser = linesP &** wordsP &* ((charP &* choiceEBP "RULD") &+ integerP)

type RopeState = [Position2]

initRope :: Int -> RopeState
initRope n = replicate n $ Position2 0 0

foldCollect :: (b -> a -> a) -> a -> [b] -> [a]
foldCollect _ a []     = [a]
foldCollect f a (b:bs) = a : foldCollect f (f b a) bs

towards :: Int -> Int -> Int
towards a b
  | b > a = pred b
  | b < a = succ b
  | otherwise = b

dragTowards :: Position2 -> Position2 -> Position2
dragTowards p1@(Position2 x1 y1) p2@(Position2 x2 y2)
  | hammingDistance p1 p2 <= 1 = p2
  | otherwise = Position2 (towards x1 x2) (towards y1 y2)

dragRope :: Direction4 -> RopeState -> RopeState
dragRope d (h:t) = r
  where
    r = walk d h : zipWith dragTowards r t

mkSteps :: [Move] -> [Direction4]
mkSteps = concatMap $ \(d, n) -> replicate n d

traceTail :: Int -> [Move] -> Int
traceTail n =
  length
    . ttraceF (displayG . fromSetG)
    . Set.fromList
    . map last
    . foldCollect dragRope (initRope n)
    . mkSteps

part1 :: [Move] -> Int
part1 = traceTail 2

part2 :: [Move] -> Int
part2 = traceTail 10

tasks =
  Tasks
    (AOC 2022 9)
    [ run_
        (dragRope E)
        [ given [Position2 1 0, Position2 0 0] [Position2 2 0, Position2 1 0]
        , given [Position2 1 1, Position2 0 0] [Position2 2 1, Position2 1 1]
        ]
    , run parser part1 [ex (CodeBlock 3) 13, part 1]
    , run parser part2 [ex (CodeBlock 7) 36, part 2]
    ]
