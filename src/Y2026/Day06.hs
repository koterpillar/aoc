module Y2026.Day06
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

type Input = Map Int [Int]

parser :: Parser Text Input
parser =
  (bidi . Map.fromList)
    <$> linesP &** tsplitP "-" &* (integerP &+ (tsplitP "," &** integerP))

bidi :: Input -> Input
bidi m =
  mapFromListS $ do
    (k, vs) <- Map.toList m
    v <- vs
    (a, b) <- [(k, v), (v, k)]
    pure (a, [b])

part1 = findMiddle

findMiddle m =
  if length m == 1
    then fst $ fromSingleE "findMiddle" $ Map.toList m
    else let m' = chomp m
          in if m' == m
               then error "fail"
               else findMiddle $ chomp m

chomp = removeDead . Map.filter (\vs -> length vs == 4)

removeDead m = Map.map (filter $ flip Set.member ks) m
  where
    ks = Map.keysSet m

part2 :: Int -> Position2 -> Position2 -> Position2 -> Input -> Text
part2 o p1 p2 p3 x = comma $ mapFindValueE "part2" (== o) g'
  where
    g = ttraceF displayG $ traceShowF length $ place (traceShowF length x)
    t = findTransform [(o1, p1), (o2, p2), (o3, p3)]
    g' = Map.mapKeys t g
    o1 = mapFindValueE "o1" (== 1) g
    o2 = mapFindValueE "o2" (== 2) g
    o3 = mapFindValueE "o3" (== 3) g
    comma (Position2 px py) = tshow px <> "," <> tshow py

findTransform :: [(Position2, Position2)] -> Position2 -> Position2
findTransform ops =
  fromJustE ("no transform: " ++ show ops)
    $ listToMaybe $ do
    (oa, pa) <- ops
    (ob, pb) <- ops
    guard $ oa /= ob
    let od = oa `pointMinus` ob
    let pd = pa `pointMinus` pb
    guard $ abs (pX od) /= abs (pY od)
    let f1 =
          if abs (pX od) == abs (pX pd)
            then id
            else \(Position2 x y) -> Position2 y x
    let pd2 = f1 pd
    let f2 =
          if pX od == pX pd2
            then id
            else \(Position2 x y) -> Position2 (negate x) y
    let pd3 = f2 pd2
    let f3 =
          if pY od == pY pd3
            then id
            else \(Position2 x y) -> Position2 x (negate y)
    let pd4 = f3 pd3
    let f = f1 . f2 . f3
    let oa' = f oa
    let f4 o = o `pointMinus` oa' `pointPlus` pa
    let f' = f4 . f
    let pa'' = f' pa
    let maps :: Position2 -> Position2 -> [()]
        maps o p =
          when ((f' o) /= p)
            $ error
            $ "Mismatch: f("
                <> show o
                <> ") = "
                <> show (f' o)
                <> " /= "
                <> show p
    maps oa pa
    maps ob pb
    pure f'

corners :: Input -> [Int]
corners = Map.keys . Map.filterWithKey (\k v -> length v == 2)

depthMap :: Int -> Input -> Map Int Int
depthMap c m = go Map.empty (Set.singleton c) 0
  where
    go :: Map Int Int -> Set Int -> Int -> Map Int Int
    go res current distance =
      if null current
        then res
        else let next =
                   Set.fromList
                     [ n
                     | c <- Set.toList current
                     , let Just ns = Map.lookup c m
                     , n <- ns
                     , Map.notMember n res
                     ]
              in go
                   (Map.union res
                      $ Map.fromList [(k, distance) | k <- Set.toList current])
                   next
                   (succ distance)

place :: Input -> Grid2 Int
place m = g
  where
    sz = floor $ sqrt @Double $ fromIntegral $ length m
    (c1:cs) = corners m
    d1 = depthMap c1 m
    [c2, c3] = filter (\c -> Map.lookup c d1 == Just (pred sz)) cs
    d2 = depthMap c2 m
    d3 = depthMap c3 m
    g = Map.fromList [(xy k, k) | k <- Map.keys m]
    xy k = Position2 (mid v1 v2) (mid v1 v3)
      where
        l d = mapLookupE "depth map" k d
        v1 = l d1
        v2 = l d2
        v3 = l d3
        mid a b = (a + b + 1 - sz) `div` 2

tasks =
  Tasks
    (AOC 2026 6)
    [ run parser part1 [ex (CodeBlock 0) 6, part 1]
    , run
        parser
        (part2 7 (Position2 11 20) (Position2 10 22) (Position2 12 20))
        [ex (CodeBlock 0) "12,22"]
    , run
        parser
        (part2 2026 (Position2 47 30) (Position2 29 59) (Position2 56 35))
        [part 2]
    ]
