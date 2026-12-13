{-# LANGUAGE GADTs #-}

module Harness (
  Puzzle (..),
  ExampleScraper (..),
  Tasks (..),
  Task,
  Step,
  AnswerLike,
  run,
  run_,
  ex,
  ex_,
  given,
  real,
  part_,
  part,
  taskTimeout,
  processTasks,
  module Miniparse,
) where

import Control.Exception (evaluate)
import Data.Set qualified as Set
import Data.String (IsString (..))
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Builder qualified as LazyText
import Data.Time (
  NominalDiffTime,
  UTCTime (..),
  getCurrentTime,
  toGregorian, diffUTCTime, nominalDiffTimeToSeconds,
 )
import Data.Void (Void)
import GHC.Clock (getMonotonicTimeNSec, getMonotonicTime)
import GHC.IO.Exception (IOException)
import HTMLEntities.Decoder (htmlEncodedText)
import Network.HTTP.Client.Conduit (Request (..))
import Network.HTTP.Simple
import System.Directory (
  createDirectoryIfMissing,
  doesFileExist,
 )
import System.FilePath (takeDirectory)
import System.IO (isEOF)
import System.Timeout qualified as Time
import Text.Printf (printf)

import Harness.Base
import Harness.Request
import Miniparse
import Utils
import qualified GHC.Clock as Time

-- | https://www.reddit.com/r/adventofcode/comments/z9dhtd/please_include_your_contact_info_in_the_useragent/
userAgent :: Text
userAgent = "github.com/koterpillar/aoc by a@koterpillar.com"

readIfExists :: Text -> IO (Maybe Text)
readIfExists fileName = do
  let fileName' = Text.unpack fileName
  exists <- doesFileExist fileName'
  if exists
    then Just <$> Text.readFile fileName'
    else pure Nothing

class Eq a => AnswerLike a where
  answerToText :: a -> Text

instance AnswerLike Text where
  answerToText = id

instance AnswerLike String where
  answerToText = Text.pack

instance AnswerLike Int where
  answerToText = Text.pack . show

instance AnswerLike Integer where
  answerToText = Text.pack . show

instance AnswerLike () where
  answerToText () = mempty

data Tasks
  = Tasks Puzzle [Task]

data Task where
  Task :: forall raw input answer. NominalDiffTime -> Parser raw input -> (input -> answer) -> [Step raw input answer] -> Task

mkTask :: Parser raw input -> (input -> answer) -> [Step raw input answer] -> Task
mkTask = Task (fromIntegral 5)

run :: Parser Text input -> (input -> answer) -> [Step Text input answer] -> Task
run = mkTask

run_ :: (input -> answer) -> [Step Void input answer] -> Task
run_ = mkTask $ Parser $ \case {}

taskTimeout :: Int -> Task -> Task
taskTimeout seconds = \case (Task _ parser solve steps) -> Task (fromIntegral seconds) parser solve steps

data Step raw input answer
  = Step (StepInput raw input) (StepAction answer)

data StepInput raw input where
  Example :: ExampleScraper -> StepInput Text input
  Actual :: StepInput Text input
  Given :: input -> StepInput raw input

inputName :: StepInput raw input -> Text
inputName (Example scraper) = tshow scraper
inputName Actual = "Actual input"
inputName (Given _) = "Given input"

data StepAction answer where
  Check :: (Eq answer, Show answer) => answer -> StepAction answer
  Display :: AnswerLike answer => StepAction answer
  Submit :: AnswerLike answer => Int -> StepAction answer

processTasks :: Tasks -> IO ()
processTasks (Tasks puzzle tasks) = do
  Text.putStrLn $ tshow puzzle
  for_ (zip [1 ..] tasks) $ \(i, Task timeout parser solve steps) -> do
    Text.putStrLn $ "Task " <> tshow i
    for_ (zip [1 ..] steps) $ \(j, step) -> do
      Text.putStrLn $ "Task " <> tshow i <> " step " <> tshow j
      result <- timed timeout $ processStep puzzle parser solve step
      case result of
        Timeout elapsed -> do
          Text.putStrLn $ "Timed out " <> showTime elapsed
          error "Timeout"
        TakenTime elapsed answer -> do
          Text.putStrLn answer
          Text.putStrLn $ "OK " <> showTime elapsed

processStep :: Puzzle -> Parser raw input -> (input -> answer) -> Step raw input answer -> IO Text
processStep puzzle parser solve (Step source action) = do
  input <- loadInput puzzle parser source
  answer <- evaluate $ solve input
  processAction puzzle source action answer

loadInput :: Puzzle -> Parser raw input -> StepInput raw input -> IO input
loadInput _ _ (Given x) = pure x
loadInput puzzle parser (Example scraper) =
  justParse parser <$> getExample puzzle scraper
loadInput puzzle parser Actual = justParse parser <$> getInput puzzle

processAction :: Puzzle -> StepInput raw input -> StepAction answer -> answer -> IO Text
processAction _ source (Check expected) actual = pure $ checkedResult (inputName source) expected actual
processAction _ _ Display actual = pure $ answerToText actual
processAction puzzle _ (Submit part) actual = do
  let text = answerToText actual
  Text.putStrLn text
  let ai = Answer part
  getAnswer puzzle ai >>= \case
    Just expected -> pure $ checkedResult (tshow ai) expected text
    Nothing -> submitAnswer puzzle ai text >> pure "Correct"

ex ::
  (Eq answer, Show answer) =>
  ExampleScraper ->
  answer ->
  Step Text input answer
ex scraper expected = Step (Example scraper) (Check expected)

ex_ :: AnswerLike answer => ExampleScraper -> Step Text input answer
ex_ scraper = Step (Example scraper) Display

given :: (Eq answer, Show answer) => input -> answer -> Step raw input answer
given input expected = Step (Given input) (Check expected)

real :: (Eq answer, Show answer) => answer -> Step Text input answer
real expected = Step Actual (Check expected)

part_ :: AnswerLike answer => Step Text input answer
part_ = Step Actual Display

part :: AnswerLike answer => Int -> Step Text input answer
part n = Step Actual (Submit n)

checkedResult :: (Eq a, Show a) => Text -> a -> a -> Text
checkedResult message expected actual
  | expected == actual = message <> " OK"
  | otherwise =
      terror $
        message <> " is " <> tshow actual <> ", but expected " <> tshow expected

data Timed a = Timeout NominalDiffTime | TakenTime NominalDiffTime a

timed :: NominalDiffTime -> IO a -> IO (Timed a)
timed timeout action = do
  t1 <- getCurrentTime
  result <- Time.timeout (floor $ timeout * 1000000) action
  t2 <- getCurrentTime
  let elapsed = diffUTCTime t2 t1
  pure $ case result of
    Just r -> TakenTime elapsed r
    Nothing -> Timeout elapsed

showTime :: NominalDiffTime -> Text
showTime elapsed
  | elapsed >= 60 = let (minutes, seconds) = (floor elapsed :: Integer) `divMod` 60 in Text.pack $ printf "%d:%02d" minutes seconds
  | elapsed >= 1 = let seconds = floor elapsed :: Integer in tshow seconds <> "s"
  | otherwise = let ms = floor (elapsed * 1000) :: Integer in tshow ms <> "ms"
