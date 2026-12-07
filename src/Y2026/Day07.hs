{-# LANGUAGE OverloadedRecordDot #-}

module Y2026.Day07
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Path
import           Utils

data LE = LE
  { m :: Map Text Rational
  , x :: Rational
  , y :: Rational
  } deriving (Eq, Ord, Show, Generic) -- sum of all points * coefficients plus c

instance Hashable LE

leMul :: Rational -> LE -> LE
leMul a l = LE (fmap (* a) l.m) (l.x * a) (l.y * a)

leAdd :: LE -> LE -> LE
leAdd a b = LE (Map.unionWith (+) a.m b.m) (a.x + b.x) (a.y + b.y)

leMC :: Text -> LE -> Rational
leMC t l = mapLookupE "leMC" t l.m

type Input = [LE] -- every le equals zero

parser :: Parser Text Input
parser = linesP &** (wordsP &* Parser go)
  where
    go [a, "is", "at", p] = mk (Map.singleton a (-1)) <$> runParse pp p
    go [a, "is", p, "from", b] =
      mk (Map.fromList [(a, -1), (b, 1)]) <$> runParse pp p
    go [b, "is", "between", a, "and", c] =
      Right $ LE (Map.fromList [(a, 1), (b, -2), (c, 1)]) 0 0
    mk :: Map Text Rational -> (Int, Int) -> LE
    mk m (x, y) = LE m (fromInteger $ toInteger x) (fromInteger $ toInteger y)
    pp = pureP (Text.replace "+" "") &* tsplitP "," &* (integerP &+ integerP)

zeroed :: Text -> LE -> LE
zeroed t l =
  case Map.lookup t l.m of
    Just 0 -> LE (Map.filter (/= 0) l.m) l.x l.y
    _      -> error $ "Expected to zero " ++ show t ++ " but got " ++ show l

substitute :: Text -> LE -> LE -> LE
substitute t replacement original =
  zeroed t $ leAdd original $ leMul (negate oc / rc) replacement
  where
    rc = leMC t replacement
    oc = leMC t original

getItem :: Input -> Text -> (Rational, Rational)
getItem m t =
  result
    $ last
    $ fromJustE "getItem"
    $ aStarDepthGoal go estimate (m, LE (Map.singleton t 1) 0 0)
  where
    result (_, t) = (t.x, t.y)
    estimate (_, le) = length le.m
    go (m, l) = do
      (ls, m') <- picks m
      common <- intersect (Map.keys ls.m) (Map.keys l.m)
      let l' = substitute common ls l
      pure (m', l')

canExclude :: Text -> LE -> Maybe (Text, LE)
canExclude t l =
  case Map.keys l.m of
    [k] ->
      if k /= t
        then Just (k, l)
        else Nothing
    [k, _] ->
      if k /= t
        then Just (k, l)
        else Nothing
    _ -> Nothing

substitute' :: Text -> LE -> LE -> Maybe LE
substitute' t replacement original
  | replacement == original = Nothing
  | Map.member t original.m = Just $ substitute t replacement original
  | otherwise = Just original

exclude :: Text -> Input -> Input
exclude t m =
  case listToMaybe (mapMaybe (canExclude t) m) of
    Just (t, l) -> mapMaybe (substitute' t l) m
    Nothing     -> m

out :: (Rational, Rational) -> Text
out (px, py) = s px <> "," <> s py
  where
    s = tshow . round

part1 :: Text -> Input -> Text
part1 t = out . flip getItem t . traceShowId . iterateSettleL (exclude t)

tasks =
  Tasks
    (AOC 2026 7)
    [ run parser (part1 "SHOVEL") [ex (CodeBlock 0) "10185,13797", part 1]
        & taskTimeout 1
    , run parser (part1 "X") [part 2] & taskTimeout 2
    ]
