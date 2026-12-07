module Y2026.Day07
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils

data Instr
  = Direct Position2
  | Offset Text Position2
  | Between Text Text
  | OtherSide Text Text
  deriving (Show)

iUnseen :: Set Text -> Instr -> Bool
iUnseen _ (Direct _)      = True
iUnseen s (Offset a _)    = Set.notMember a s
iUnseen s (Between a b)   = Set.notMember a s && Set.notMember b s
iUnseen s (OtherSide a b) = Set.notMember a s && Set.notMember b s

type Input = Map Text [Instr]

parser :: Parser Text Input
parser =
  Map.fromListWith (++) . map (second (: []))
    <$> linesP &** (wordsP &* unconsP &* (idP &= Parser go))
  where
    go ["is", "at", p]                  = Direct <$> runParse pp p
    go ["is", p, "from", o]             = Offset o <$> runParse pp p
    go ["is", "between", o1, "and", o2] = Right $ Between o1 o2
    pp = pureP (Text.replace "+" "") &* position2P

comma (Position2 px py) = tshow px <> "," <> tshow py

part1 :: Input -> Text
part1 = comma . flip getItem "SHOVEL" . traceShowId

getItem :: Input -> Text -> Position2
getItem m t = fromJustE "getItem" $ go mempty t
  where
    go seen t =
      if Set.member t seen
        then Nothing
        else ch (Set.insert t seen) t
               $ traceShowId
               $ filter (iUnseen seen)
               $ fromMaybe []
               $ Map.lookup (traceShowF (length seen, ) t) m
    ch _ _ [] = Nothing
    ch _ _ (Direct p:_) = Just p
    ch seen t (Offset o p:rest) = (pointPlus p <$> go seen o) <|> ch seen t rest
    ch seen t (Between o1 o2:rest) =
      (half <$> go seen o1 <*> go seen o2) <|> ch seen t rest
    ch seen t (OtherSide o1 o2:rest) =
      (otherside <$> go seen o1 <*> go seen o2) <|> ch seen t rest

half :: Position2 -> Position2 -> Position2
half (Position2 x1 y1) (Position2 x2 y2) =
  Position2 ((x1 + x2) `div` 2) ((y1 + y2) `div` 2)

otherside :: Position2 -> Position2 -> Position2
otherside p1 p2 = p2 `pointPlus` p2 `pointMinus` p1

part2 :: Input -> Text
part2 = comma . flip getItem "X" . enhance

enhance :: Input -> Input
enhance m =
  foldr
    (uncurry $ Map.insertWith (++))
    m
    [r | (k, is) <- Map.toList m, i <- is, r <- rev k i]
  where
    rev _ (Direct _)    = []
    rev a (Offset b p)  = [(b, [Offset a (mempty `pointMinus` p)])]
    rev b (Between a c) = [(a, [OtherSide b c]), (c, [OtherSide b a])]

tasks =
  Tasks
    (AOC 2026 7)
    [ run parser part1 [ex (CodeBlock 0) "10185,13797", part 1] & taskTimeout 2
    , run parser part2 [part 2] & taskTimeout 2
    ]
