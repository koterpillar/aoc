{-# LANGUAGE IncoherentInstances #-}

module Y2026.Day12 (
  tasks,
) where

import Control.Monad (filterM)
import Control.Monad.Identity
import Data.Map.Strict qualified as Map
import Data.Semigroup
import Data.Set qualified as Set
import Data.Text qualified as Text

import AOC
import Grid
import Memo
import Path
import Utils

type MRoom = Grid2 ()

type RRoom = Grid2 Char

type Room = (MRoom, RRoom)

type Input = Map Char Room

mkRoom :: Char -> RRoom -> MRoom -> (Char, Room)
mkRoom c a b = (c, (b, a))

parser :: Parser Text Input
parser = Map.fromList <$> tsplitP "\n\n\n" &** tsplitP "\n\n" &* ap3P mkRoom (pureP $ Text.head . Text.drop 6) charGridP charGridP

roomMax :: Grid2 i -> Int
roomMax r = b
 where
  (Position2 0 0, Position2 b _) = boundsG r

roomSize :: Grid2 i -> Int
roomSize = succ . roomMax

pathMRoom :: MRoom -> Position2 -> Position2 -> Maybe Int
pathMRoom r p1 p2 = fmap (succ . length) $ aStarDepthGoal go (manhattanDistance p2) p1
 where
  inRoom = insideBounds $ boundsG r
  go p = do
    d <- allDir4
    let p' = walk d p
    guard $ inRoom p' && not (Map.member p' r)
    pure p'

astarM :: forall a c m. (Monad m, Ord a, Show a) => (a -> m [(a, Int)]) -> (a -> m Bool) -> a -> m [(a, Int)]
astarM expand isGoal start = go [(start, 0)] mempty
 where
  go [] closed = filterM (isGoal . fst) $ Map.toList closed
  go ((a, c) : open) closed = do
    g <- isGoal a
    let closed' = Map.insertWith min a c closed
    if g
      then go open closed'
      else do
        next <- filter (\(b, c) -> maybe True (\c' -> c' > c) $ Map.lookup b closed) . map (second (+ c)) <$> expand a
        let open' = foldr (uncurry pqInsert) open next
        go open' closed'

pqInsert :: Ord c => a -> c -> [(a, c)] -> [(a, c)]
pqInsert a c [] = [(a, c)]
pqInsert a c (e@(_, c') : es)
  | c > c' = e : pqInsert a c es
  | otherwise = (a, c) : e : es

iSize :: Int -> Input -> Int
iSize z i = roomSize (fst $ targetRoom i) ^ succ z

isOut :: Int -> Input -> Position2 -> Position2 -> Bool
isOut z i start p = manhattanDistance start p > 1 && or [p.x < 0, p.y < 0, p.x >= s, p.y >= s]
 where
  s = iSize z i

sameBorder :: Grid2 i -> Position2 -> Position2 -> Bool
sameBorder r p1 p2 = or $ map (\f -> f p1 && f p2) [\p -> p.x == 0, \p -> p.y == 0, \p -> p.x == s, \p -> p.y == s]
 where
  s = roomMax r

type Traversals = Map Position2 [(Position2, Int)]

type Go m = Int -> Room -> m Traversals

traversals :: Input -> Int -> Room -> (Traversals)
traversals i z0 r0 = stateMemo2 go (\rgo -> rgo z0 r0)
 where
  starts :: Monad m => Go m -> Int -> Room -> m [Position2]
  starts _ 0 (r, _) = pure $ filter (flip Map.notMember r) (borderG r)
  starts rgo z (_, r) =
    fmap join $
      for (borderG r) $ \op -> do
        let ir = mapLookupE "ir" (mapLookupE "ir index" op r) i
        ips <- filter (sameBorder r op) . Map.keys <$> rgo (pred z) ir
        -- traceShowM $ ("starts", z, "op", op, "ips", ips)
        pure $ map (unzoomP z i op) ips

  expand :: Monad m => Go m -> Int -> Room -> Position2 -> Position2 -> m [(Position2, Int)]
  expand _ 0 (r, _) start p = pure $ do
    d <- allDir4
    let p' = walk d p
    guard $ Map.notMember p' r
    when (p == start) $ guard $ insideBounds (boundsG r) p'
    pure (p', 1)
  expand rgo z (_, r) start p = do
    let (op, ip) = zoomP z i p
    let ir = mapLookupE "ir" (mapLookupE ("ir index from " <> show p) op r) i
    ips' <- fromMaybe [] . Map.lookup ip <$> rgo (pred z) ir
    pure $ flip map ips' $ \(ip', d) -> (unzoomP z i op ip', d)

  go :: Monad m => Go m -> Go m
  go rgo z r = do
    ss <- starts rgo z r
    pms <- for ss $ \p -> (p,) <$> astarM (expand rgo z r p) (pure . isOut z i p) p
    pure $ Map.filter (not . null) $ Map.fromList pms

zoomP :: Int -> Input -> Position2 -> (Position2, Position2)
zoomP z i p = (op, ip)
 where
  s = iSize (pred z) i
  op = pointDiv s p
  ip = omap (`mod` s) p

unzoomP :: Int -> Input -> Position2 -> Position2 -> Position2
unzoomP z i = omap2 (\o i -> o * s + i)
 where
  s = iSize (pred z) i

paths :: Int -> Input -> [((Position2, Position2), Int)]
paths z i = [((p1, p2), d) | (p1, ps) <- Map.toList t, (p2, d) <- ps]
 where
  t = traversals i z $ targetRoom i

targetRoom :: Input -> Room
targetRoom = mapLookupE "targetRoom" 'T'

across :: Int -> Input -> Position2 -> Position2 -> Bool
across z i p1 p2 = p1.x == 0 && p2.x == iSize z i

solve :: Int -> Input -> Int
solve z i = case maybeMinimum $ map snd $ filter (uncurry (across z i) . fst) p of
  Just r -> pred r
  Nothing -> error $ "No path across: " ++ show p
 where
  p = paths z i

scraper :: ExampleScraper
scraper = CodeBlock 0

tasks =
  Tasks
    (AOC 2026 12)
    [ run parser (solve 0) [ex scraper 6]
    , run parser (solve 1) [ex scraper 40]
    , run parser (solve 8) [ex scraper 19472200, part 1]
    ]
