{-# LANGUAGE Strict #-}

module Y2022.Day20
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

withIndices :: [Int] -> [(Int, Int)]
withIndices = flip zip [0 ..]

unIndices :: [(Int, Int)] -> [Int]
unIndices = map fst

mix :: Int -> [Int] -> [Int]
mix times ns = unIndices $ iterateNL times go $ withIndices ns
  where
    go x = foldl' (flip mix1) x [0 .. l - 1]
    l = length ns

mix1 :: Int -> [(Int, Int)] -> [(Int, Int)]
mix1 n ns = ns2
  where
    l = length ns
    i = fromJustE "mix1" $ findIndex ((== n) . snd) ns
    (v@(vv, _), ns1) = sremove i ns
    i' = addMod (length ns1) i vv
    ns2 = sinsert i' v ns1

coordinates ns = sum $ map get [1000, 2000, 3000]
  where
    i0 = fromJustE "part1" $ elemIndex 0 ns
    l = length ns
    get i = ns !! addMod l i0 i

part1 = coordinates . mix 1

assert1 = unIndices . mix1 0 . withIndices

part2 = coordinates . mix 10 . map (811589153 *)

tasks =
  Tasks
    (AOC 2022 20)
    -- mix 1
    [ run parser assert1 [ex scraper [2, 1, -3, 3, -2, 0, 4]]
    , run parser part1 [ex scraper 3, part 1]
    , run parser part2 [ex scraper 1623178306, part 2]
    ]
  where
    parser = linesP &** integerP
    scraper = CodeBlock 0
