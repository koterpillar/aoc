module Y2021.Day18
  ( tasks
  ) where

import           Data.Aeson

import           AOC
import           Utils

data Snail a
  = PNumber Int
  | PPair (Snail a) (Snail a)
  deriving (Ord, Eq)

instance Show a => Show (Snail a) where
  show (PNumber n)   = show n
  show (PPair n1 n2) = "[" <> show n1 <> "," <> show n2 <> "]"

data SnailCtx a
  = SCRoot
  | SCLeft (SnailCtx a) (Snail a)
  | SCRight (Snail a) (SnailCtx a)
  deriving (Ord, Eq)

instance Show a => Show (SnailCtx a) where
  show SCRoot          = "@"
  show (SCLeft ctx r)  = "[" <> show ctx <> "," <> show r <> "]"
  show (SCRight l ctx) = "[" <> show l <> "," <> show ctx <> "]"

type SLoc a = (Snail a, SnailCtx a)

sToLoc :: Snail a -> SLoc a
sToLoc s = (s, SCRoot)

sFromLoc :: SLoc a -> Snail a
sFromLoc (s, SCRoot)        = s
sFromLoc (l, SCLeft ctx r)  = sFromLoc (PPair l r, ctx)
sFromLoc (r, SCRight l ctx) = sFromLoc (PPair l r, ctx)

scUp, scLeft, scRight :: SLoc a -> Maybe (SLoc a)
scUp (_, SCRoot)        = Nothing
scUp (l, SCLeft ctx r)  = Just (PPair l r, ctx)
scUp (r, SCRight l ctx) = Just (PPair l r, ctx)

scLeft (PNumber _, _)   = Nothing
scLeft (PPair l r, ctx) = Just (l, SCLeft ctx r)

scRight (PNumber _, _)   = Nothing
scRight (PPair l r, ctx) = Just (r, SCRight l ctx)

type SnailInt = Snail Int

type SLocInt = SLoc Int

magnitude :: SnailInt -> Int
magnitude (PNumber n)   = n
magnitude (PPair n1 n2) = 3 * magnitude n1 + 2 * magnitude n2

snadd :: SnailInt -> SnailInt -> SnailInt
snadd n1 n2 = snreduce $ PPair n1 n2

snexplode :: SnailInt -> Maybe SnailInt
snexplode = fmap (sFromLoc . uncurry afterExplode) . findExploding 0 . sToLoc

type AfterExplode = (Maybe Int, Maybe Int)

afterExplode :: SLocInt -> AfterExplode -> SLocInt
afterExplode (t, SCRight l ctx) (Just n, rr) =
  afterExplode (t, SCRight (addToRightmost n l) ctx) (Nothing, rr)
afterExplode (t, SCLeft ctx r) (rl, Just n) =
  afterExplode (t, SCLeft ctx (addToLeftmost n r)) (rl, Nothing)
afterExplode l ae =
  case scUp l of
    Nothing -> l
    Just l' -> afterExplode l' ae

findExploding :: Int -> SLocInt -> Maybe (SLocInt, AfterExplode)
findExploding _ (PNumber _, _) = Nothing
findExploding d (PPair (PNumber nl) (PNumber nr), ctx)
  | d >= 4 = Just ((PNumber 0, ctx), (Just nl, Just nr))
  | otherwise = Nothing
findExploding d l =
  let d' = d + 1
   in (scLeft l >>= findExploding d') <|> (scRight l >>= findExploding d')

addToLeftmost :: Int -> SnailInt -> SnailInt
addToLeftmost n (PNumber n') = PNumber (n + n')
addToLeftmost n (PPair l r)  = PPair (addToLeftmost n l) r

addToRightmost :: Int -> SnailInt -> SnailInt
addToRightmost n (PNumber n') = PNumber (n + n')
addToRightmost n (PPair l r)  = PPair l (addToRightmost n r)

snsplit :: SnailInt -> Maybe SnailInt
snsplit = fmap sFromLoc . go . sToLoc
  where
    go :: SLocInt -> Maybe SLocInt
    go l@(PPair {}, _) = (scLeft l >>= go) <|> (scRight l >>= go)
    go (PNumber n, c)
      | n < 10 = Nothing
      | otherwise =
        let n' = fromIntegral n / 2
            t' = PPair (PNumber $ floor n') (PNumber $ ceiling n')
         in Just (t', c)

snreduce :: SnailInt -> SnailInt
snreduce t = (snreduce <$> snexplode t <|> snreduce <$> snsplit t) & fromMaybe t

snsum :: [SnailInt] -> SnailInt
snsum = foldl1 snadd

part1 :: [SnailInt] -> Int
part1 = magnitude . snsum

part2 ns = maximum [magnitude (snadd n1 n2) | n1 <- ns, n2 <- ns]

tasks =
  Tasks
    (AOC 2021 18)
    [ run_
        (snsplit . PNumber)
        [ given 9 Nothing
        , given 11 (Just $ parse "[5,6]")
        , given 12 (Just $ parse "[6,6]")
        ]
    , run
        snailIntP
        snexplode
        [ ex (Inline "[[[[[9,8],1],2],3],4]") (Just $ parse "[[[[0,9],2],3],4]")
        , ex (Inline "[7,[6,[5,[4,[3,2]]]]]") (Just $ parse "[7,[6,[5,[7,0]]]]")
        , ex
            (Inline "[[3,[2,[1,[7,3]]]],[6,[5,[4,[3,2]]]]]")
            (Just $ parse "[[3,[2,[8,0]]],[9,[5,[4,[3,2]]]]]")
        , ex
            (Inline
               "[[[[4,0],[5,0]],[[[4,5],[2,6]],[9,5]]],[7,[[[3,7],[4,3]],[[6,3],[8,8]]]]]")
            (Just
               $ parse
                   "[[[[4,0],[5,4]],[[0,[7,6]],[9,5]]],[7,[[[3,7],[4,3]],[[6,3],[8,8]]]]]")
        ]
    , run
        snailIntP
        magnitude
        [ex (Inline "[[[[0,7],4],[[7,8],[6,0]]],[8,1]]") 1384]
    , run_
        snsum
        -- sum example 1
        [ given (pairs 4) (parse "[[[[1,1],[2,2]],[3,3]],[4,4]]")
        -- sum example 2
        , given (pairs 5) (parse "[[[[3,0],[5,3]],[4,4]],[5,5]]")
        -- sum example 3
        , given (pairs 6) (parse "[[[[5,0],[7,4]],[5,5]],[6,6]]")
        ]
    , run_
        (uncurry snadd)
        -- add example 1
        [ given
            (parse "[[[[4,3],4],4],[7,[[8,4],9]]]", parse "[1,1]")
            (parse "[[[[0,7],4],[[7,8],[6,0]]],[8,1]]")
        -- add example 2
        , given
            ( parse "[[[0,[4,5]],[0,0]],[[[4,5],[2,6]],[9,5]]]"
            , parse "[7,[[[3,7],[4,3]],[[6,3],[8,8]]]]")
            (parse "[[[[4,0],[5,4]],[[7,7],[6,0]]],[[8,[7,7]],[[7,9],[5,0]]]]")
        ]
    , run
        parser
        snsum
        [ ex
            scraper
            (parse
               "[[[[6,6],[7,6]],[[7,7],[7,0]]],[[[7,7],[7,7]],[[7,8],[9,9]]]]")
        ]
    , run parser part1 [ex scraper 4140, part 1]
    , run parser part2 [ex scraper 3993, part 2]
    ]
  where
    pairs n = [PPair (PNumber x) (PNumber x) | x <- [1 .. n]]
    parser = linesP &** snailIntP
    scraper = CodeBlock 7

instance FromJSON SnailInt where
  parseJSON p = PNumber <$> parseJSON p <|> mkPair <$> parseJSON p
    where
      mkPair [l, r] = PPair l r

snailIntP :: Parser Text SnailInt
snailIntP = jsonP

parse :: Text -> SnailInt
parse = justParse snailIntP
