module Y2024.Day10
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

parser :: Parser Text (Grid2 Int)
parser = digitGridP

trailHeads :: Grid2 Int -> [Position2]
trailHeads = filterTuple (== 0) . Map.toList

type TrailEval a = Set Position2 -> Position2 -> a

tEnd :: TrailEval Position2
tEnd _ end = end

tPath :: TrailEval (Set Position2)
tPath path end = Set.insert end path

trailScore ::
     forall a. (Ord a, Show a)
  => TrailEval a
  -> Grid2 Int
  -> Position2
  -> Int
trailScore te g = Set.size . go Set.empty
  where
    go :: Set Position2 -> Position2 -> Set a
    go visited pos =
      case Map.lookup pos g of
        Just 9 -> Set.singleton $ te visited pos
        Nothing -> Set.empty
        Just v ->
          Set.unions $ do
            let visited' = Set.insert pos visited
            dir <- allDir4
            let pos' = walk dir pos
            guard $ Map.lookup pos' g == Just (succ v)
            pure $ go visited' pos'

go :: (Grid2 Int -> Position2 -> Int) -> Grid2 Int -> Int
go trailEval g = sum $ traceShowId $ map (trailEval g) $ trailHeads g

part1 :: Grid2 Int -> Int
part1 = go $ trailScore tEnd

part2 :: Grid2 Int -> Int
part2 = go $ trailScore tPath

tasks =
  Tasks
    (AOC 2024 10)
    [ run parser part1 [ex scraper 36, part 1]
    , run
        parser
        part2
        [ ex (CodeBlock 5) 3
        , ex (CodeBlock 7) 13
        , ex (CodeBlock 8) 227
        , ex scraper 81
        , part 2
        ]
    ]
  where
    scraper = CodeBlock 4
