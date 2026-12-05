module Y2026.Day05
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           Numeric

import           AOC
import           Utils

data Button
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | Octal
  | Backspace
  deriving (Eq, Ord, Show)

parser :: Parser Text [Button]
parser = wordsP &** buttonP

buttonP :: Parser Text Button
buttonP = pureP (Text.drop 1 . Text.dropEnd 1) &* charactersP &* Parser go
  where
    go [a]
      | isDigit a = Right $ Append (digitToInt a)
      | otherwise = Left $ "Unexpected: " ++ show a
    go ['*', a]
      | isDigit a = Right $ Multiply (digitToInt a)
      | otherwise = Left $ "Unexpected: " ++ show a
    go ['/', a]
      | isDigit a = Right $ Divide (digitToInt a)
      | otherwise = Left $ "Unexpected: " ++ show a
    go [a, '-', '>', b]
      | all isDigit [a, b] = Right $ Replace (digitToInt a) (digitToInt b)
      | otherwise = Left $ "Unexpected: " ++ show [a, '-', '>', b]
    go "oct" = Right Octal
    go "bksp" = Right Backspace

digitToInt :: Char -> Int
digitToInt c = read [c]

move :: Int -> Button -> Int
move n (Append x) = n * 10 + x
move n (Multiply x) = n * x
move n (Divide x) = n `div` x
move n (Replace x y) =
  fromDigits
    $ map
        (\d ->
           if d == x
             then y
             else d)
    $ toDigits n
move n Octal = fromDigits $ toDigitsBase 8 n
move n Backspace = n `div` 10

part1 buttons = sum $ expand $ expand $ expand $ Set.singleton 0
  where
    expand a =
      Set.union a $ Set.fromList [move n b | n <- Set.toList a, b <- buttons]

move' :: Int -> Button -> Maybe Int
move' n b =
  let n' = move n b
   in if n' > 9999
        then Nothing
        else Just n'

expand2 buttons current =
  if Set.null new
    then current
    else expand2 buttons (Set.union current new)
  where
    generated =
      Set.fromList
        [n' | n <- Set.toList current, b <- buttons, Just n' <- [move' n b]]
    new = Set.difference generated current

part2 buttons = sum $ iterateSettleL (expand2 buttons) $ Set.singleton 0

tasks =
  Tasks
    (AOC 2026 5)
    [ run_ (uncurry move) [given (11, Octal) 13]
    , run parser part1 [ex (CodeBlock 0) 4268, part 1]
    , run parser part2 [ex (CodeBlock 0) 35332647, part 2]
    ]
