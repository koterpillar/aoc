module Y2023.Day19 (
  tasks,
) where

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Harness
import Memo
import Ranges (Ranges)
import Ranges qualified
import Utils

data Category
  = X
  | M
  | A
  | S
  deriving (Bounded, Enum, Eq, Generic, Ord, Show)

instance Hashable Category

data Sign
  = LessThan
  | GreaterThan
  deriving (Bounded, Enum, Eq, Generic, Ord, Show)

instance Hashable Sign

data Expr
  = Expr Category Sign Int
  deriving (Eq, Generic, Ord, Show)

instance Hashable Expr

data Workflow
  = Condition Expr Workflow
  | Goto Text
  | Accept
  | Reject
  deriving (Eq, Generic, Ord, Show)

instance Hashable Workflow

type Workflows = Map Text [Workflow]

type Part = Map Category Int

rating :: Category -> Part -> Int
rating = mapLookupE "rating"

totalRating :: Part -> Int
totalRating = sum . Map.elems

categoryP :: Parser Char Category
categoryP = choiceEBP "xmas"

partP :: Parser Text Part
partP =
  ( pureP (Text.drop 1 . Text.dropEnd 1)
      &* tsplitP ","
      &** (tsplitP "=" &* ((charP &* categoryP) &+ integerP))
  )
    &* pureP Map.fromList

exprP :: Parser Text Expr
exprP =
  uncurryAgain Expr
    <$> ( charactersP
            &* ( unconsP
                   &* ( categoryP
                          &= ( unconsP
                                 &* (choiceEBP "<>" &= (pureP Text.pack &* integerP))
                             )
                      )
               )
        )

workflowP :: Parser Text Workflow
workflowP =
  (Accept <$ requireP "A")
    &| (Reject <$ requireP "R")
    &| (tsplitP ":" &* ap2P Condition exprP workflowP)
    &| (Goto <$> idP)

workflowsP :: Parser [Text] Workflows
workflowsP =
  traverseP
    ( tsplitP "{"
        &* (idP &+ (pureP (Text.dropEnd 1) &* (tsplitP "," &** workflowP)))
    )
    &* pureP Map.fromList

parser :: Parser Text (Workflows, [Part])
parser = lineGroupsP &* (workflowsP &+ traverseP partP)

exprEval :: Expr -> Part -> Bool
exprEval (Expr c s v) p = rating c p `signOp` v
 where
  signOp = op s
  op LessThan = (<)
  op GreaterThan = (>)

accepts :: Workflows -> Text -> Part -> Bool
accepts w i p = go p $ mapLookupE "accepts.go" i w
 where
  go _ [] = error "accepts: empty workflow"
  go _ (Accept : _) = True
  go _ (Reject : _) = False
  go p (Goto i' : _) = accepts w i' p
  go p (Condition e w : ws)
    | exprEval e p = go p (w : ws)
    | otherwise = go p ws

part1 :: Workflows -> [Part] -> Int
part1 w = sum . map totalRating . filter (accepts w "in")

type MetaPart = Map Category Ranges

metaPartAll :: MetaPart
metaPartAll = Map.fromList [(c, Ranges.singleton 1 4000) | c <- enumerate]

metaPartCount :: MetaPart -> Int
metaPartCount = product . map Ranges.lengthInclusive . toList

exprNegate :: Expr -> Expr
exprNegate (Expr c LessThan v) = Expr c GreaterThan $ pred v
exprNegate (Expr c GreaterThan v) = Expr c LessThan $ succ v

metaCondition :: Expr -> MetaPart -> MetaPart
metaCondition (Expr c s v) = Map.adjust (go s) c
 where
  go LessThan = Ranges.subtract (Ranges.singleton (pred v) 4000)
  go GreaterThan = Ranges.subtract (Ranges.singleton 1 $ succ v)

metaAccepts :: Workflows -> Text -> MetaPart -> Int
metaAccepts w i p = go p $ mapLookupE "metaAccepts.go" i w
 where
  go _ [] = error "empty workflow"
  go p (Accept : _) = metaPartCount p
  go _ (Reject : _) = 0
  go p (Goto i' : _) = metaAccepts w i' p
  go p (Condition e w : ws) = r1 + r2
   where
    p1 = metaCondition e p
    p2 = metaCondition (exprNegate e) p
    r1 = go p1 (w : ws)
    r2 = go p2 ws

part2 :: Workflows -> Int
part2 w = metaAccepts w "in" metaPartAll

testWorkflows :: Workflows
testWorkflows =
  Map.fromList
    [ ("hax", [Condition (Expr X GreaterThan 2000) Accept, Reject])
    , ("hbx", [Condition (Expr X LessThan 2001) Accept, Reject])
    , ("h1m", [Condition (Expr M GreaterThan 2000) (Goto "hax"), Goto "hbx"])
    ]

tasks =
  Tasks
    (AOC 2023 19)
    [ run parser (uncurry part1) [ex scraper 19114, part 1]
    , -- metaPartCount all
      run_ metaPartCount [given metaPartAll (4000 ^ 4)]
    , -- metaAccepts empty
      run_
        (metaAccepts (Map.singleton "in" [Accept]) "in")
        [given metaPartAll (4000 ^ 4)]
    , run_
        (\workflow -> metaAccepts testWorkflows workflow metaPartAll)
        -- metaAccepts x > 2000
        [ given "hax" (4000 ^ 4 `div` 2)
        , -- metaAccepts x < 2001
          given "hbx" (4000 ^ 4 `div` 2)
        , -- metaAccepts m then x
          given "h1m" (4000 ^ 4 `div` 2)
        ]
    , run parser (part2 . fst) [ex scraper 167409079868000, part 2]
    ]
 where
  scraper = CodeBlock 0
