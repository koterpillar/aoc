module Y2026.Day04
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Utils

type Barcode = [Maybe Char]

parser :: Parser Text [Barcode]
parser =
  linesP
    &** charactersP
    &** pureP
          (\case
             '?' -> Nothing
             c -> Just c)

minInstruction :: Barcode -> Int
minInstruction b =
  fromMaybe (length b) $ find (isJust . mkInstruction b) [1 .. pred $ length b]

mkInstruction :: Barcode -> Int -> Maybe [Char]
mkInstruction b l = traverse findSymbol $ transpose $ chunksOf l b
  where
    findSymbol = sameSymbol . nubOrd . join . map toList
    sameSymbol []  = Just '-'
    sameSymbol [x] = Just x
    sameSymbol _   = Nothing

part1 = sum . map minInstruction

part2 = minInstruction . join

tasks =
  Tasks
    (AOC 2026 4)
    [ run parser part1 [ex (CodeBlock 0) 16, part 1]
    , run parser part2 [ex (CodeBlock 1) 16, part 2]
    ]
