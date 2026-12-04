module Y2021.Day04
  ( tasks
  ) where

import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

bSize :: Int
bSize = 5

type Board = Grid2 Int

bLines :: [[Position2]]
bLines = horizontal ++ vertical
  where
    horizontal =
      [[Position2 x y | x <- [0 .. bSize - 1]] | y <- [0 .. bSize - 1]]
    vertical = transpose horizontal

bWin :: Set Int -> Board -> Bool
bWin drawn board =
  or $ do
    line <- bLines
    let values = mapMaybe (`mapLookup` board) line
    pure $ all (`setMember` drawn) values

bScore :: Set Int -> Board -> Int
bScore drawn = sum . filter (not . (`setMember` drawn)) . toList

data Play = Play
  { pBoards        :: [Board]
  , pNumbers       :: [Int]
  , pLastNumber    :: Maybe Int
  , pPlayedNumbers :: Set Int
  } deriving (Eq, Show)

parsePlayP :: Parser Text Play
parsePlayP =
  lineGroupsP
    &* unconsP
    &* parseNumbersLine
    &= traverseP parseBoard
    &* pureP (uncurry mkPlay)
  where
    parseNumbersLine = singleP &* integersP ","
    mkPlay numbers boards = Play boards numbers Nothing mempty
    parseBoardLine = integersSpaceP
    parseBoard = traverseP parseBoardLine &* Parser mkBoard
    mkBoard lns
      | length lns == bSize && all ((== bSize) . length) lns =
        Right $ fromMatrixG lns
      | otherwise = error $ "Incorrect board size: " ++ show lns

pWinningScore :: Play -> [Int]
pWinningScore Play {..} = do
  board <- filter (bWin pPlayedNumbers) pBoards
  lastNumber <- maybeToList pLastNumber
  pure $ bScore pPlayedNumbers board * lastNumber

pStep :: Play -> Maybe Play
pStep play@Play {..} =
  case pNumbers of
    [] -> Nothing
    nextNumber:remainingNumbers ->
      Just
        $ play
            { pPlayedNumbers = setInsert nextNumber pPlayedNumbers
            , pLastNumber = Just nextNumber
            , pNumbers = remainingNumbers
            , pBoards = filter (not . bWin pPlayedNumbers) pBoards
            }

pAllWins :: Play -> [Int]
pAllWins = concatMap pWinningScore . iterateMaybe pStep

part1 :: Play -> Int
part1 = head . pAllWins

part2 :: Play -> Int
part2 = last . pAllWins

tasks =
  Tasks
    (AOC 2021 4)
    -- Expected win
    [ run_ (bWin drawn) [given board True]
    -- Board score
    , run_ (bScore drawn) [given board 3]
    -- Parsed numbers count
    , run parsePlayP (length . pNumbers) [ex scraper 27]
    -- Parsed board count
    , run parsePlayP (length . pBoards) [ex scraper 3]
    , run parsePlayP part1 [ex scraper 4512, part 1]
    , run parsePlayP part2 [ex scraper 1924, part 2]
    ]
  where
    board = fromMatrixG [[1, 2], [3, 1]]
    drawn = setFromList [1, 2]
    scraper = CodeBlock 0
