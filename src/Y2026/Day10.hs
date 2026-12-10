module Y2026.Day10
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Memo
import           Path
import           Utils

data Item
  = Robot
  | Crystal
  | Shelter
  deriving (Ord, Eq, Show, Bounded, Enum, Generic)

instance Hashable Item

type Grid = Grid2 Item

instance GridItem Item where
  showInGrid Robot   = '@'
  showInGrid Crystal = '#'
  showInGrid Shelter = 'S'

parser :: Parser Text [Grid]
parser = lineGroupsP &** (pureP Text.unlines &* charGridP)

shelterRobots :: Grid -> Int
shelterRobots g = sum $ map (shelterRobot g) [r | (r, Robot) <- Map.toList g]

shelterRobot :: Grid -> Position2 -> Int
shelterRobot g r =
  length $ fromJustE "shelterRobots" $ aStarDepthGoal move distToShelter r
  where
    shelters = [s | (s, Shelter) <- Map.toList g]
    distToShelter p = minimum [manhattanDistance s p | s <- shelters]
    move p = do
      d <- allDir4
      let p' = walk d p
      guard $ Map.lookup p' g /= Just Robot
      guard $ Map.lookup p' g /= Just Crystal
      pure p'

part1 :: [Grid] -> Int
part1 = product . map shelterRobots

shelterBroadcast :: Grid -> Int
shelterBroadcast g0 =
  length
    $ fromJustE "part 2 path"
    $ aStarDepth move distToShelter (== shelters) rs
  where
    (gr, g) = Map.partition (== Robot) $ ttraceF displayG g0
    rs = sort $ Map.keys gr
    shelters = sort $ Map.keys $ Map.filter (== Shelter) g
    distToShelter ps = maximum [distance g s p | (s, p) <- zip shelters ps]
    move ps = do
      d <- allDir4
      let ps' =
            sort
              $ flip map ps $ \p ->
              let p' = walk d p
               in if Map.lookup p' g == Just Crystal
                    then p
                    else p'
      guard $ length ps' == length ps
      guard $ ps /= ps'
      pure ps'
    distance :: Grid -> Position2 -> Position2 -> Int
    distance = unsafeMemo3 distance'
    distance' gg p1 p2 =
      length
        $ fromJustE "part 2 inner path"
        $ aStarDepthGoal move2 (manhattanDistance p2) p1
      where
        move2 p = do
          d <- allDir4
          let p' = walk d p
          guard $ Map.lookup p' gg /= Just Crystal
          pure p'

part2 :: [Grid] -> Int
part2 = product . map shelterBroadcast

scraper :: ExampleScraper
scraper = CodeBlock 0

tasks =
  Tasks
    (AOC 2026 10)
    [ run parser part1 [ex scraper 48384, part 1]
    , run
        parser
        (shelterBroadcast . fromJustE "ex" . listToMaybe)
        [ex scraper 21]
    , run parser (map shelterBroadcast) [ex scraper [21, 16, 34]]
    , run parser part2 [part 2] & taskTimeout 120
    ]
