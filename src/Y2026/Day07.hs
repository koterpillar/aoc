module Y2026.Day07
  ( tasks
  ) where

import qualified Data.Map  as Map
import qualified Data.Set  as Set
import qualified Data.Text as Text

import           AOC
import           Grid
import           Utils
import           Z3A

data Instr
  = Direct Position2
  | Offset Text Position2
  | Between Text Text
  deriving (Eq, Ord, Show)

iKeys :: Instr -> [Text]
iKeys (Direct _)    = []
iKeys (Offset a _)  = [a]
iKeys (Between a b) = [a, b]

iUnseen :: Set Text -> Instr -> Bool
iUnseen s = all (flip Set.notMember s) . iKeys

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
part1 = comma . flip getItem "SHOVEL"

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

half :: Position2 -> Position2 -> Position2
half (Position2 x1 y1) (Position2 x2 y2) =
  Position2 ((x1 + x2) `div` 2) ((y1 + y2) `div` 2)

part2 :: Input -> Text
part2 = comma . runZ3 . solve2 "X"

allKeys :: Input -> Set Text
allKeys m =
  Set.fromList $ do
    (k, is) <- Map.toList m
    i <- is
    k : iKeys i

mkZPoint :: Position2 -> Z3 (AST, AST)
mkZPoint (Position2 x y) = do
  vx <- mkInteger (fromIntegral x)
  vy <- mkInteger (fromIntegral y)
  pure (vx, vy)

solve2 :: Text -> Input -> Z3 Position2
solve2 t m = do
  ks <-
    fmap Map.fromList
      $ for (Set.toList $ allKeys m) $ \k -> do
      x <- mkFreshIntVar $ Text.unpack k ++ "x"
      y <- mkFreshIntVar $ Text.unpack k ++ "y"
      pure (k, (x, y))
  let kx k = fst $ mapLookupE "kx" k ks
  let ky k = snd $ mapLookupE "ky" k ks
  for_ (Map.toList m) $ \(b, is) ->
    for_ is $ \case
      Direct p -> do
        (vx, vy) <- mkZPoint p
        optimizeAssert =<< mkEq (kx b) vx
        optimizeAssert =<< mkEq (ky b) vy
      Offset a p -> do
        (vx, vy) <- mkZPoint p
        optimizeAssert =<< mkEq (kx b) =<< mkAdd [kx a, vx]
        optimizeAssert =<< mkEq (ky b) =<< mkAdd [ky a, vy]
      Between a c -> do
        xab <- mkSub [kx b, kx a]
        yab <- mkSub [ky b, ky a]
        xbc <- mkSub [kx c, kx b]
        ybc <- mkSub [ky c, ky b]
        optimizeAssert =<< mkEq xab xbc
        optimizeAssert =<< mkEq yab ybc
  m <- optimizeRun
  tx <- fromInteger . fromJustE "tx" <$> evalInt m (kx t)
  ty <- fromInteger . fromJustE "ty" <$> evalInt m (ky t)
  let result = Position2 tx ty
  when (result == Position2 0 0) $ error "zero result"
  pure result

test =
  Map.fromList
    [ ("A", [Between "X" "B"])
    , ("B", [Between "A" "Y", Direct (Position2 3 6)])
    , ("Y", [Direct (Position2 4 8)])
    ]

tasks =
  Tasks
    (AOC 2026 7)
    [ run parser part1 [ex (CodeBlock 0) "10185,13797", part 1] & taskTimeout 2
    , run_ part2 [given test "1,2"]
    , run parser part2 [part 2] & taskTimeout 2
    ]
