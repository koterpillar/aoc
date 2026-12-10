{-# LANGUAGE DeriveFoldable #-}

module Path (
  module Path,
  HashSet,
  Hashable (..),
) where

import Data.Graph.AStar qualified as AStar
import Data.HashSet (HashSet)
import Data.HashSet qualified as HashSet
import Data.Hashable (Hashable (..))

import Utils

hashSetFromList :: (Eq a, Hashable a) => [a] -> HashSet a
hashSetFromList = HashSet.fromList

data Tree edge node = Tree
  { treeNode :: node
  , treeBranches :: [(edge, Tree edge node)]
  }
  deriving (Eq, Foldable, Ord, Show)

moveTree ::
  (pos -> [move]) -> (move -> pos -> Maybe pos) -> pos -> Tree move pos
moveTree generate apply = mtc
 where
  mtc start = Tree start children
   where
    childNodes =
      catMaybes [(move,) <$> apply move start | move <- generate start]
    children = map go childNodes
    go (move, childNode) = (move, mtc childNode)

aStar ::
  (Hashable a, Num c, Ord a, Ord c) =>
  -- | possible moves
  (a -> [a]) ->
  -- | cost of the move
  (a -> a -> c) ->
  -- | estimate distance to goal, MUST NOT overestimate
  (a -> c) ->
  -- | is this the goal?
  (a -> Bool) ->
  -- | start
  a ->
  -- | path to goal
  Maybe [a]
aStar moves = AStar.aStar (hashSetFromList . moves)

aStarGoal ::
  (Hashable a, Num c, Ord a, Ord c) =>
  -- | possible moves
  (a -> [a]) ->
  -- | cost of the move
  (a -> a -> c) ->
  -- | estimate distance to goal, MUST NOT overestimate, MUST be zero only at the goal
  (a -> c) ->
  -- | start
  a ->
  -- | path to goal
  Maybe [a]
aStarGoal moves cost distanceToGoal = aStar moves cost distanceToGoal isGoal
 where
  isGoal = (== 0) . distanceToGoal

aStarDepth ::
  (Hashable a, Num c, Ord a, Ord c) =>
  -- | possible moves
  (a -> [a]) ->
  -- | estimate distance to goal, MUST NOT overestimate
  (a -> c) ->
  -- | is this the goal?
  (a -> Bool) ->
  -- | start
  a ->
  -- | path to goal
  Maybe [a]
aStarDepth moves = aStar moves (const $ const 1)

aStarDepthGoal ::
  (Hashable a, Num c, Ord a, Ord c) =>
  -- | possible moves
  (a -> [a]) ->
  -- | estimate distance to goal, MUST NOT overestimate, MUST be zero only at the goal
  (a -> c) ->
  -- | start
  a ->
  -- | path to goal
  Maybe [a]
aStarDepthGoal moves distanceToGoal = aStarDepth moves distanceToGoal isGoal
 where
  isGoal = (== 0) . distanceToGoal
