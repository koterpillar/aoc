{-# LANGUAGE OverloadedRecordDot #-}

module Y2026.Day09
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Path
import           Utils

data Trace
  = Obstruction
  | Damaged
  | Trace (Set Direction4)
  deriving (Eq, Ord, Show, Generic)

instance Hashable Trace

traceChars :: [(Char, Char, Trace, Int)]
traceChars =
  [ ('#', '#', Obstruction, 0)
  , ('.', '·', Damaged, 0)
  , ('|', '│', mkTrace N S, 2)
  , ('-', '─', mkTrace E W, 3)
  , ('F', '┌', mkTrace E S, 5)
  , ('7', '┐', mkTrace W S, 7)
  , ('L', '└', mkTrace E N, 11)
  , ('J', '┘', mkTrace W N, 13)
  ]

traceInfo :: Trace -> (Char, Char, Trace, Int)
traceInfo t =
  case find (\(_, _, i, _) -> i == t) traceChars of
    Just r  -> r
    Nothing -> error $ "Invalid trace: " ++ show t

traces :: [Trace]
traces = [t | (_, _, t, _) <- traceChars, t /= Obstruction, t /= Damaged]

instance GridItem Trace where
  showInGrid t =
    let (_, c, _, _) = traceInfo t
     in c

mkTrace :: Direction4 -> Direction4 -> Trace
mkTrace a b = Trace $ Set.fromList [a, b]

type Board = Grid2 Trace

parser :: Parser Text Board
parser = charGridP' $ choiceP [(c, i) | (c, _, i, _) <- traceChars]

isTrace :: Trace -> Bool
isTrace (Trace _) = True
isTrace _         = False

connectsTo :: Direction4 -> Trace -> Bool
connectsTo d (Trace ds)  = Set.member d ds
connectsTo d Obstruction = False
connectsTo d Damaged     = False

bLookup :: Position2 -> Board -> Maybe Trace
bLookup p g = eraseDamaged $ fromMaybe Obstruction $ Map.lookup p g
  where
    eraseDamaged Damaged = Nothing
    eraseDamaged x       = Just x

bCandidates :: Board -> Position2 -> [Trace]
bCandidates g p = do
  t <- traces
  for_ allDir4 $ \d ->
    for_ (bLookup (walk d p) g) $ \t1 ->
      guard
        $ (if connectsTo (reverse4 d) t1
             then id
             else not)
        $ connectsTo d t
  pure t

other :: Trace -> Direction4 -> Direction4
other (Trace ds) d = fromSingleE "other" $ toList $ Set.delete d ds

follow :: Position2 -> Direction4 -> Board -> Position2
follow p d g = r
  where
    p' = walk d p
    t = mapLookupE "follow" p' g
    r =
      case t of
        Damaged    -> p'
        t@Trace {} -> follow p' (other t (reverse4 d)) g

bCandidates2 :: Board -> Position2 -> [Trace]
bCandidates2 g p =
  if null c2
    then c1 -- Last piece connects to itself all the time, ignore that
    else c2
  where
    c1 = bCandidates g p
    c2 = do
      t@(Trace ds) <- c1
      let [d1, d2] = toList ds
      guard $ follow p d1 g /= follow p d2 g
      pure t

restoreTraces :: (Board -> Position2 -> [Trace]) -> Board -> Board
restoreTraces candidates = iterateSettleL go
  where
    go g = Map.union (Map.mapWithKey (restore g) g) g
    restore :: Board -> Position2 -> Trace -> Trace
    restore g p Damaged =
      case candidates g p of
        [c] -> c
        []  -> error $ "Cannot restore at " ++ show (ttrace (displayG g) p)
        _   -> Damaged
    restore _ _ t = t

printTime :: Board -> Int
printTime g =
  sum $ do
    let (p0, _) = boundsG g
    (p, i) <- Map.toList g
    guard $ i /= Obstruction
    let (_, _, _, t) = traceInfo i
    let (Position2 x y) = p `pointMinus` p0
    let factor = 1 + y + 1000 * x
    pure $ t * factor

part1 :: Board -> Int
part1 = printTime . ttraceF displayG . restoreTraces bCandidates

part2 :: Board -> Int
part2 =
  printTime
    . ttraceF displayG
    . restoreTraces bCandidates2
    . restoreTraces bCandidates

tasks =
  Tasks
    (AOC 2026 9)
    [ run
        parser
        part1
        [ ex (CodeBlock 5) 50104
        , ex (CodeBlock 0) 290521
        , ex (CodeBlock 6) 1853455
        , part 1
        ]
    , run
        parser
        part2
        [ex (CodeBlock 0) 662985, ex (CodeBlock 6) 2663193, part 2]
    ]
