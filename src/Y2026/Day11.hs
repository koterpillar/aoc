module Y2026.Day11 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import AOC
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
part1 = foldl' eval 2026

eval :: Int -> Instr -> Int
eval acc (Instr o n iff) = evalIf iff acc $ op o n

ia :: Maybe If -> Int -> Bool
ia Nothing _ = True
ia (Just (If Lt n)) a = a < n
ia (Just (If Gt n)) a = a > n

evalIf :: Maybe If -> Int -> (Int -> Int) -> Int
evalIf c a f
  | ia c a = f a
  | otherwise = a

rop :: Op -> Int -> Int -> Int
rop Add a b = b - a
rop Sub a b = a - b

reval :: Instr -> Set Int -> Set Int
reval (Instr o n Nothing) r = Set.map (rop o n) r
reval (Instr o n c) r = Set.filter (not . ia c) r `Set.union` Set.filter (ia c) (Set.map (rop o n) r)

part2a :: [Instr] -> Int
part2a = length . foldr (\i r -> traceShowF length $ reval i r) (Set.singleton 2026)

-- l is included, r is not
data Segment = Segment {l :: Maybe Int, r :: Maybe Int, a :: Int, b :: Int} deriving (Eq, Ord)

instance Show Segment where
  show s = "[" ++ maybe "∞" show s.l ++ ".." ++ maybe "∞" show s.r ++ ") " ++ show s.b ++ " " ++ signa s.a ++ "x"
   where
    signa 1 = "+"
    signa (-1) = "-"

sId :: Segment
sId = Segment Nothing Nothing 1 0

interpolate :: Int -> Int -> Int -> Int -> Int -> Int
interpolate a1 a2 b1 b2 a = (a - a1) * (b2 - b1) `div` (a2 - a1)

sApplyIm :: Int -> Segment -> Int
sApplyIm x s = x * s.a + s.b

sApplyImRev :: Int -> Segment -> Int
sApplyImRev y s = s.a * (y - s.b) -- assume |a| is 1

sInL :: Int -> Segment -> Bool
sInL x s = all ((>=) x) s.l

sInR :: Int -> Segment -> Bool
sInR x s = all ((<) x) s.r

sIn :: Int -> Segment -> Bool
sIn x s = sInL x s && sInR x s

sApply :: Int -> Segment -> Maybe Int
sApply x s = if sIn x s then Just $ sApplyIm x s else Nothing

sNotEmpty :: Segment -> Bool
sNotEmpty s = and $ (<) <$> s.l <*> s.r

sSplit :: Int -> Segment -> ([Segment], [Segment])
sSplit y s = flipY $ (v [s{r = Just $ pred x}], v [s{l = Just x}])
 where
  flipY (s1, s2) = if s.a > 0 then (s1, s2) else (s2, s1)
  x = sApplyImRev y s
  v = filter sNotEmpty

seval :: [Segment] -> Instr -> [Segment]
seval ss i = traceShowF length $ sort $ concatMap (seval1 i) ss

seval1 :: Instr -> Segment -> [Segment]
seval1 (Instr Add v Nothing) s = [s{b = v + s.b}]
seval1 (Instr Sub v Nothing) s = [s{b = v - s.b, a = negate s.a}]
seval1 i@(Instr _ _ (Just (If c v))) s =
  let (s1, s2) = sSplit v s
      i' = uncond i
   in case c of
        Lt -> concatMap (seval1 i') s1 ++ s2
        Gt -> s1 ++ concatMap (seval1 i') s2

sInput :: [Instr] -> [Segment]
sInput = foldl' seval [sId]

part1s :: [Instr] -> Int
part1s = fromSingleE "part1s" . mapMaybe (sApply 2026) . sInput

sContainsY :: Int -> Segment -> Bool
sContainsY y s = flip sIn s $ sApplyImRev y s

part2s :: [Instr] -> Int
part2s = countIf (sContainsY 2026) . sInput

scraper :: ExampleScraper
scraper = CodeBlock 0

tasks =
  Tasks
    (AOC 2026 11)
    [ run parser part1 [ex scraper 3545, part 1]
    , run parser part2a [ex scraper 40]
    , run parser part1s [ex scraper 3545, part 1] & taskTimeout 60
    , run parser part2s [ex scraper 40, part 2]
    ]
