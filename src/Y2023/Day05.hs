module Y2023.Day05 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Harness
import Ranges (Ranges)
import Ranges qualified
import Utils

str1 :: [Int] -> Ranges
str1 = foldr (\x -> Ranges.union (Ranges.singleton x $ succ x)) Ranges.empty

str2 :: [Int] -> Ranges
str2 [] = Ranges.empty
str2 (x : l : r) = Ranges.union (Ranges.singleton x $ x + l) (str2 r)

data Offset = Offset
  { oDst :: Int
  , oSrc :: Int
  , oLen :: Int
  }
  deriving (Eq, Ord, Show)

oSrcRange :: Offset -> Ranges
oSrcRange o = Ranges.singleton (oSrc o) (oSrc o + oLen o)

oIntersect :: Offset -> Ranges -> Ranges
oIntersect o = Ranges.unsafeFromList . go . Ranges.toList
 where
  go [] = []
  go ((a, b) : rs)
    | b <= oSrc o = go rs
    | oSrc o + oLen o < a = []
    | otherwise = (max a (oSrc o), min b (oSrc o + oLen o)) : go rs

oShift :: Offset -> Ranges -> Ranges
oShift o = Ranges.unsafeFromList . map shift . Ranges.toList
 where
  shift (a, b) = (a + c, b + c)
  c = oDst o - oSrc o

newtype Transform = Transform
  { tOffsets :: [Offset]
  }
  deriving (Eq, Ord, Show)

tApply :: Transform -> Ranges -> Ranges
tApply (Transform offsets) d = go offsets d Ranges.empty
 where
  go [] d rd = Ranges.union d rd
  go (o : os) d rd =
    go os (Ranges.subtract or d) (Ranges.union (oShift o $ oIntersect o d) rd)
   where
    or = oSrcRange o

tApplyAll :: [Transform] -> Ranges -> Ranges
tApplyAll transforms s = foldl' (flip tApply) s transforms

data Problem = Problem
  { pSeeds :: [Int]
  , pTransforms :: [Transform]
  }
  deriving (Eq, Ord, Show)

parser =
  lineGroupsP
    &* unconsP
    &* ( uncurry Problem
           <$> ( (singleP &* pureP (Text.drop 7) &* integersP " ")
                   &= traverseP
                     ( pureP tail
                         &* ( Transform
                                <$> traverseP
                                  ( tsplitP " "
                                      &* ap3P
                                        Offset
                                        integerP
                                        integerP
                                        integerP
                                  )
                            )
                     )
               )
       )

plantAll :: ([Int] -> Ranges) -> Problem -> Int
plantAll str (Problem seeds transforms) =
  fromJustE "no minimum" $ Ranges.minimum $ tApplyAll transforms $ str seeds

part1 = plantAll str1

part2 = plantAll str2

tasks =
  Tasks
    (AOC 2023 5)
    [ run_ Ranges.minimum [given (Ranges.singleton 20 30) (Just 20)]
    , run
        parser
        (\(Problem _ (t1 : _)) -> tApply t1 $ str1 [79])
        [ex scraper (str1 [81])]
    , run
        parser
        (\(Problem s (t1 : _)) -> tApply t1 $ str1 s)
        [ex scraper (str1 [81, 14, 57, 13])]
    , run parser part1 [ex scraper 35, part 1]
    , run parser part2 [ex scraper 46, part 2]
    ]
 where
  scraper = CodeBlock 0
