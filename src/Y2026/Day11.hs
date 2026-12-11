module Y2026.Day11 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import AOC
import Ranges qualified
import Utils

data Op = Add | Sub deriving (Show)

op :: Op -> Int -> Int -> Int
op Add a b = a + b
op Sub a b = a - b

data Instr = Instr Op Int (Maybe If) deriving (Show)

uncond (Instr o v _) = Instr o v Nothing

data Brk = Lt | Gt deriving (Show)

data If = If Brk Int deriving (Show)

parser :: Parser Text [Instr]
parser = linesP &** wordsP &* Parser go
 where
  go ("acc" : "=" : "acc" : "+" : n : rest) = Instr Add <$> runParse integerP n <*> runParse ifP rest
  go ("acc" : "=" : n : "-" : "acc" : rest) = Instr Sub <$> runParse integerP n <*> runParse ifP rest

ifP :: Parser [Text] (Maybe If)
ifP = Parser go
 where
  go [] = pure Nothing
  go ["if", "acc", "<", n] = Just <$> If Lt <$> runParse integerP n
  go ["if", "acc", ">", n] = Just <$> If Gt <$> runParse integerP n

part1 :: [Instr] -> Int
part1 = flip eval 2026

eval :: [Instr] -> Int -> Int
eval = flip $ foldl' eval1

eval1 :: Int -> Instr -> Int
eval1 acc (Instr o n iff) = evalIf iff acc $ op o n

ia :: Maybe If -> Int -> Bool
ia Nothing _ = True
ia (Just (If Lt n)) a = a < n
ia (Just (If Gt n)) a = a > n

iaNot :: Maybe If -> Maybe If
iaNot = fmap $ \case
  If Lt n -> If Gt $ pred n
  If Gt n -> If Lt $ succ n

evalIf :: Maybe If -> Int -> (Int -> Int) -> Int
evalIf c a f
  | ia c a = f a
  | otherwise = a

rop :: Op -> Int -> Int -> Int
rop Add a b = b - a
rop Sub a b = a - b

type Ranges = Ranges.Ranges

rangeRop :: Op -> Int -> Ranges -> Ranges
rangeRop o n = Ranges.stitch . Ranges.fromList . map (uncurry go) . Ranges.toList
 where
  f = rop o n
  go x1 x2 = (y1, y2)
   where
    [y1, y2'] = sort $ map f [x1, pred x2]
    y2 = succ y2'

rangeIa :: Maybe If -> Ranges -> Ranges
rangeIa c = Ranges.fromList . traceShowF ("ia",) . go c . Ranges.toList
 where
  go Nothing x = x
  go c@(Just (If Lt n)) (x@(x1, x2) : r)
    | x1 >= n = []
    | x2 >= n = [(x1, n)]
    | otherwise = x : go c r
  go (Just (If Gt n)) (x@(x1, x2) : r)
    | x1 > n = x : r
    | x2 > succ n = (succ n, x2) : r
    | otherwise = go c r
  go _ [] = []

reval :: Instr -> Ranges -> Ranges
reval (Instr o n Nothing) r = rangeRop o n r
reval (Instr o n c) r = Ranges.union r1 r2
 where
  r1 = rangeIa c $ rangeRop o n r
  r2 = rangeIa (iaNot c) r

part2 :: [Instr] -> Int
part2 = Ranges.length . foldr (\i r -> traceShowId $ reval i r) (Ranges.singleton 2026 2027)

scraper :: ExampleScraper
scraper = CodeBlock 0

tasks =
  Tasks
    (AOC 2026 11)
    [ run parser part1 [ex scraper 3545, part 1]
    , run parser part2 [ex scraper 40, part 2]
    ]
