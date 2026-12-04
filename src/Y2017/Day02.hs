module Y2017.Day02
  ( tasks
  ) where

import           AOC
import           Utils

lineChecksum :: [Int] -> Int
lineChecksum lst = maximum lst - minimum lst

checksum :: [[Int]] -> Int
checksum = sum . map lineChecksum

divideDivisible :: [Int] -> Int
divideDivisible lst =
  fromJustE "divideDivisible"
    $ findTuple (== 0)
    $ map (uncurry divMod)
    $ filter (uncurry (/=))
    $ liftA2 (,) lst lst

tasks =
  Tasks
    (AOC 2017 2)
    [ run parser checksum [ex (CodeBlock 0) 18, part 1]
    , run parser (sum . map divideDivisible) [ex (CodeBlock 1) 9, part 2]
    ]
  where
    parser = linesP &** integersSpaceP
