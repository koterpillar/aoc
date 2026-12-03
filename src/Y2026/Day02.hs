module Y2026.Day02
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

parser :: Parser Text [Char]
parser = filter (/= '\n') <$> charactersP

type Tape = [Char]

tape :: Tape
tape = cycle "roygbv"

step :: Tape -> Char -> (Int, Tape)
step (_:t) c =
  let (h, t') = span (/= c) t
   in (length h + 1, t')

part1 :: [Char] -> Int
part1 instr = go instr tape
  where
    go [] _ = 0
    go (c:r) t =
      let (n, t') = step t c
       in n + go r t'

part2 :: [Char] -> Int
part2 = part1 . arrange tape . mapFromListCount

maxStep :: Tape -> Map Char Int -> (Int, Tape)
maxStep t m = maximum [(n, t') | c <- Map.keys m, let (n, t') = step t c]

arrange :: Tape -> Map Char Int -> [Char]
arrange t@(h:_) m =
  if null m
    then ""
    else case Map.lookup h m of
           Nothing ->
             let (_, t') = maxStep t m
              in arrange t' m
           Just n -> replicate n h ++ arrange t (Map.delete h m)

tasks =
  Tasks
    (AOC 2026 2)
    (Inline "roygbv")
    parser
    [ task part1 11 & taskPart 1
    , Assert "part 2 e 1" 33 (part2 "vrvbvg")
    , Assert "part 2 e 2" 55 (part2 "groovyyoyo")
    , Assert "part 2 e 3" 103 (part2 "roygbvroygbvroygbv")
    , taskBlind part2 & taskPart 2
    ]
