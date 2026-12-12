{-# LANGUAGE TypeFamilies #-}

module Grid (
  module Grid,
  LazyByteString,
  pixelZoom,
  pixelCheckerOffset,
  pixelCheckerSize,
  AdditiveGroup (..),
  VectorSpace (..),
  (^*),
  MonoFunctor (..),
) where

import Data.Hashable (Hashable (..))
import Data.Map qualified as Map
import Data.MonoTraversable
import Data.Text qualified as Text
import Data.VectorSpace

import Grid.Pixel
import Utils

data Position2 = Position2
  { x :: !Int
  , y :: !Int
  }
  deriving (Eq, Generic, Ord)

instance Show Position2 where
  showsPrec d p =
    showParen (d > 10) $
      showString "P "
        . showsPrec 11 p.x
        . showString " "
        . showsPrec 11 p.y

instance Hashable Position2

instance AdditiveGroup Position2

instance VectorSpace Position2

type instance Element Position2 = Int

instance MonoFunctor Position2 where
  omap f (Position2 x y) = Position2 (f x) (f y)

omap2 :: (Int -> Int -> Int) -> Position2 -> Position2 -> Position2
omap2 f p q = Position2 (f p.x q.x) (f p.y q.y)

omap3 :: (Int -> Int -> Int -> Int) -> Position2 -> Position2 -> Position2 -> Position2
omap3 f p q r = Position2 (f p.x q.x r.x) (f p.y q.y r.y)

omapF :: (Foldable f, Functor f) => (f Int -> Int) -> f Position2 -> Position2
omapF f ps = Position2 (f $ fmap (.x) ps) (f $ fmap (.y) ps)

pointDiv :: Int -> Position2 -> Position2
pointDiv d = omap (`div` d)

pointApplyRelative ::
  Position2 -> (Position2 -> Position2) -> Position2 -> Position2
pointApplyRelative origin fn p = fn (p ^-^ origin) ^+^ origin

pointRotateLeft :: Position2 -> Position2
pointRotateLeft (Position2 x y) = Position2 y (-x)

pointRotateRight :: Position2 -> Position2
pointRotateRight (Position2 x y) = Position2 (-y) x

manhattanDistance :: Position2 -> Position2 -> Int
manhattanDistance (Position2 x1 y1) (Position2 x2 y2) =
  abs (x2 - x1) + abs (y2 - y1)

hammingDistance :: Position2 -> Position2 -> Int
hammingDistance (Position2 x1 y1) (Position2 x2 y2) =
  max (abs $ x2 - x1) (abs $ y2 - y1)

type Grid2 a = Map Position2 a

boundsG :: Grid2 a -> (Position2, Position2)
boundsG = pointBounds . Map.keys

insideBounds :: (Position2, Position2) -> Position2 -> Bool
insideBounds (pmin, pmax) p =
  inRange pmin.x pmax.x p.x && inRange pmin.y pmax.y p.y

wrapBounds :: (Position2, Position2) -> Position2 -> Position2
wrapBounds = uncurry $ omap3 wrapRange

pointBounds :: (Foldable f, Functor f) => f Position2 -> (Position2, Position2)
pointBounds ps = (omapF minimum ps, omapF maximum ps)

borderG :: Grid2 i -> [Position2]
borderG g = [Position2 x y | x <- [x1, x2], y <- [y1 .. y2]] ++ [Position2 x y | x <- [succ x1 .. pred x2], y <- [y1, y2]]
 where
  (Position2 x1 y1, Position2 x2 y2) = boundsG g

shrinkWithG :: Int -> (a -> a -> a) -> Grid2 a -> Grid2 a
shrinkWithG scale fn = Map.mapKeysWith fn $ pointDiv scale

-- | Given significant values, remaps integers to a smaller range, preserving
-- their relative order to all the significant values.
compressValues :: [Int] -> Int -> Int
compressValues xs = f
 where
  xss = sort xs
  mv = Map.fromList $ zip xss [1, 3 ..]
  f x =
    case Map.lookupLE x mv of
      Just (x', v)
        | x == x' -> v
        | otherwise -> succ v
      Nothing -> 0

-- | Compress X and Y ranges of the points separately.
compressPoints :: [Position2] -> Position2 -> Position2
compressPoints ps = \(Position2 x y) -> Position2 (cx x) (cy y)
 where
  cx = compressValues $ map (.x) ps
  cy = compressValues $ map (.y) ps

class GridItem a where
  showInGrid :: a -> Char
  showPixel :: a -> Pixel
  showPixel = defaultPixel . showInGrid

instance GridItem Char where
  showInGrid = id

instance GridItem () where
  showInGrid = const '#'

instance GridItem Int where
  showInGrid i
    | i < 0 = '-'
    | i >= 10 = '+'
    | otherwise = chr (ord '0' + i)

instance GridItem Direction4 where
  showInGrid E = '>'
  showInGrid S = 'v'
  showInGrid W = '<'
  showInGrid N = '^'

showInGridMaybe :: GridItem a => Maybe a -> Char
showInGridMaybe = maybe middleDot showInGrid

displayG :: GridItem a => Grid2 a -> Text
displayG = displayG' showInGrid

middleDot :: Char
middleDot = '·'

displayG' :: (a -> Char) -> Grid2 a -> Text
displayG' fn =
  Text.unlines . map (Text.pack . map (maybe middleDot fn)) . toMatrixG

displayPixels :: GridItem a => PixelDisplayOptions -> Grid2 a -> LazyByteString
displayPixels = displayPixels' showPixel

displayPixels' ::
  (a -> Pixel) -> PixelDisplayOptions -> Grid2 a -> LazyByteString
displayPixels' fn opts =
  kittyDisplay opts . map (map (maybe bgPixel fn)) . toMatrixG

data Direction4
  = E
  | N
  | W
  | S
  deriving (Bounded, Enum, Eq, Generic, Ord, Show)

instance Hashable Direction4

allDir4 :: [Direction4]
allDir4 = [minBound .. maxBound]

turnLeft :: Direction4 -> Direction4
turnLeft S = E
turnLeft d = succ d

turnRight :: Direction4 -> Direction4
turnRight E = S
turnRight d = pred d

reverse4 :: Direction4 -> Direction4
reverse4 = turnLeft . turnLeft

data Direction8
  = E_
  | NE
  | N_
  | NW
  | W_
  | SW
  | S_
  | SE
  deriving (Bounded, Enum, Eq, Generic, Ord, Show)

instance Hashable Direction8

allDir8 :: [Direction8]
allDir8 = [minBound .. maxBound]

adjacent4 :: Position2 -> [Position2]
adjacent4 p = [walk d p | d <- allDir4]

adjacent8 :: Position2 -> [Position2]
adjacent8 p = [walk d p | d <- allDir8]

class Walkable2 d where
  walkN :: Int -> d -> Position2 -> Position2

walk :: Walkable2 d => d -> Position2 -> Position2
walk = walkN 1

walked :: Walkable2 d => d -> Lens' Position2 Position2
walked d = lens (walk d) (const $ walkN (-1) d)

instance Walkable2 d => Walkable2 (Maybe d) where
  walkN _ Nothing = id
  walkN i (Just d) = walkN i d

instance Walkable2 Direction4 where
  walkN n E (Position2 x y) = Position2 (x + n) y
  walkN n W (Position2 x y) = Position2 (x - n) y
  walkN n N (Position2 x y) = Position2 x (y - n)
  walkN n S (Position2 x y) = Position2 x (y + n)

instance Walkable2 Direction8 where
  walkN n E_ = walkN n E
  walkN n NE = walkN n N . walkN n E
  walkN n N_ = walkN n N
  walkN n NW = walkN n N . walkN n W
  walkN n W_ = walkN n W
  walkN n SW = walkN n S . walkN n W
  walkN n S_ = walkN n S
  walkN n SE = walkN n S . walkN n E

fromMatrixG :: [[a]] -> Grid2 a
fromMatrixG = mapFromList . concat . zipWith makeLine [0 ..]
 where
  makeLine y = zipWith (makePoint y) [0 ..]
  makePoint y x v = (Position2 x y, v)

fromSetG :: Set Position2 -> Grid2 ()
fromSetG = Map.fromSet (const ())

toMatrixG :: Map Position2 a -> [[Maybe a]]
toMatrixG m =
  [[mapLookup (Position2 x y) m | x <- [xmin .. xmax]] | y <- [ymin .. ymax]]
 where
  (Position2 xmin ymin, Position2 xmax ymax) = boundsG m

normaliseG :: Grid2 a -> Grid2 a
normaliseG g = Map.mapKeys (^-^ pmin) g
 where
  (pmin, _) = boundsG g
