{-# LANGUAGE AllowAmbiguousTypes #-}
module Ranges where

import Data.List (uncons)
import Data.List.Extra (unsnoc)

import Utils.Trace

-- Ranges are an ordered list of non-overlapping intervals.
-- Type parameter means how the right boundary of each is treated: I means
-- closed [a, b] (inclusive), E means half-open [a, b) (exclusive)

data I
data E
newtype Ranges b = Ranges
  { toList :: [(Int, Int)]
  }
  deriving (Eq, Ord, Show)

type RangesI = Ranges I
type RangesE = Ranges E

empty :: Ranges b
empty = Ranges []

class Boundary boundary where
  _touching :: Int -> Int
  _mk1 :: Int -> Int -> (Int, Int)
  _length1 :: Int -> Int -> Int
  _inRange :: (Int, Int) -> Int -> Bool

instance Boundary I where
  _touching = succ
  _mk1 a b
    | a > b = error $ "Ranges.one I: negative interval " <> show (a, b)
    | otherwise = (a, b)
  _length1 a b = succ $ b - a
  _inRange (a, b) x = a <= x && x <= b

instance Boundary E where
  _touching = id
  _mk1 a b
    | a > b = error $ "Ranges.one E: negative interval " <> show (a, b)
    | a == b = error $ "Ranges.one E: empty interval " <> show (a, b)
    | otherwise = (a, b)
  _length1 a b = b - a
  _inRange (a, b) x = a <= x && x < b

-- Doesn't check that the intervals are ordered and non-intersecting
unsafeFromList :: forall b. Boundary b => [(Int, Int)] -> Ranges b
unsafeFromList = Ranges . map (uncurry $ _mk1 @b)

one :: forall b. Boundary b => Int -> Int -> Ranges b
one a b = Ranges [_mk1 @b a b]

singleton :: Int -> Ranges I
singleton a = Ranges [(a, a)]

_apply :: (Int -> Int -> Ranges b -> Ranges b) -> Ranges b -> Ranges b -> Ranges b
_apply f y x = foldr (uncurry f) x $ toList y

union :: forall b. Boundary b => Ranges b -> Ranges b -> Ranges b
union (Ranges a) (Ranges b) = Ranges $ go a b
 where
  go :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)]
  go [] x = x
  go x [] = x
  go x1@((a1, b1) : r1) x2@((a2, b2) : r2)
    | a2 == _touching @b b1 = (a1, b2) : go r1 r2
    | a1 == _touching @b b2 = (a2, b1) : go r1 r2
    | b1 < a2 = (a1, b1) : go r1 x2
    | b2 < a1 = (a2, b2) : go x1 r2
    | otherwise = go ((min a1 a2, max b1 b2) : r1) x2

fromList :: forall b. Boundary b => [(Int, Int)] -> Ranges b
fromList = foldr (union @b . uncurry one) empty

_remove1 :: Int -> Int -> Ranges E -> Ranges E
_remove1 a b = unsafeFromList . go . toList
 where
  go [] = []
  go ((c, d) : rs)
    | b <= c = (c, d) : rs
    | d <= a = (c, d) : go rs
    | a <= c && d <= b = go rs
    | a <= c = (b, d) : go rs
    | d <= b = (c, a) : go rs
    | otherwise = (c, a) : (b, d) : go rs

subtract :: Ranges E -> Ranges E -> Ranges E
subtract = _apply _remove1

minimum :: Ranges b -> Maybe Int
minimum = fmap (fst . fst) . uncons . toList

maximum :: Ranges I -> Maybe Int
maximum = fmap (snd . snd) . unsnoc . toList

length :: forall b. Boundary b => Ranges b -> Int
length = sum . map (uncurry $ _length1 @b) . toList

member :: forall b. Boundary b => Int -> Ranges b -> Bool
member x (Ranges rs) = any (flip (_inRange @b) x) rs
