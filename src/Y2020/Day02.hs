module Y2020.Day02
  ( tasks
  ) where

import qualified Data.Text as Text

import           AOC
import           Miniparse
import           Utils

data Policy = Policy
  { pOne  :: Int
  , pTwo  :: Int
  , pChar :: Char
  } deriving (Ord, Eq, Show)

parsePolicy :: Parser Text [(Policy, Text)]
parsePolicy = linesP &** tsplitP ": " &* policyP &+ idP
  where
    policyP =
      (\((pOne, pTwo), pChar) -> Policy {..})
        <$> wordsP &* (tsplitP "-" &* integerP &+ integerP) &+ charP

isValid1 :: Policy -> Text -> Bool
isValid1 Policy {..} t = inRange pOne pTwo $ Text.count (Text.singleton pChar) t

isValid2 :: Policy -> Text -> Bool
isValid2 Policy {..} t = (at pOne == pChar) /= (at pTwo == pChar)
  where
    at i = Text.index t (i - 1)

countValid :: (a -> b -> Bool) -> [(a, b)] -> Int
countValid = countIf . uncurry

tasks =
  Tasks
    (AOC 2020 2)
    [ run parsePolicy (countValid isValid1) [ex scraper 2, part 1]
    , run parsePolicy (countValid isValid2) [ex scraper 1, part 2]
    ]
  where
    scraper = CodeBlock 0
