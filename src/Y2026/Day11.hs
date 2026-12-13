module Y2026.Day11 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Harness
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

newtype Ranges = Ranges
  { rlist :: [(Int, Int)]
  }
  deriving (Eq, Ord, Show)

lengthInclusive :: Ranges -> Int
lengthInclusive = sum . map (succ . uncurry Prelude.subtract) . rlist

rangeRop :: Op -> Int -> Ranges -> Ranges
rangeRop Add a = Ranges . map (\(x1, x2) -> (x1 - a, x2 - a)) . rlist
rangeRop Sub a = Ranges . reverse . map (\(x1, x2) -> (a - x2, a - x1)) . rlist

rangeIa :: Maybe If -> Ranges -> Ranges
rangeIa c = Ranges . go c . rlist
 where
  go Nothing x = x
  go c@(Just (If Lt n)) (x@(x1, x2) : r)
    | x1 >= n = []
    | x2 >= n = [(x1, pred n)]
    | otherwise = x : go c r
  go (Just (If Gt n)) (x@(x1, x2) : r)
    | x1 > n = x : r
    | x2 > n = (succ n, x2) : r
    | otherwise = go c r
  go _ [] = []

union2 :: Ranges -> Ranges -> Ranges
union2 (Ranges a) (Ranges b) = Ranges $ go a b
 where
  go :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)]
  go [] x = x
  go x [] = x
  go x1@((a1, b1) : r1) x2@((a2, b2) : r2)
    | b1 == pred a2 = (a1, b2) : go r1 r2
    | b2 == pred a1 = (a2, b1) : go r1 r2
    | b1 < a2 = (a1, b1) : go r1 x2
    | b2 < a1 = (a2, b2) : go x1 r2
    | otherwise = go ((min a1 a2, max b1 b2) : r1) x2

reval :: Instr -> Ranges -> Ranges
reval (Instr o n Nothing) r = rangeRop o n r
reval (Instr o n c) r = union2 r1 r2
 where
  r1 = rangeIa c $ rangeRop o n r
  r2 = rangeIa (iaNot c) r

tt :: Ranges -> Ranges
tt r = (let l = length (rlist r) in if l > 20 then traceShow l else traceShowId) r

part2 :: [Instr] -> Int
part2 = lengthInclusive . foldr (\i r -> tt $ reval i r) (Ranges [(2026, 2026)])

scraper :: ExampleScraper
scraper = CodeBlock 0

tasks =
  Tasks
    (AOC 2026 11)
    [ run parser part1 [ex scraper 3545, part 1]
    , run parser part2 [ex scraper 40, part 2] & taskTimeout 600
    ]
