module Harness.Log (LogMessage (..), logMessage) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (NominalDiffTime)
import System.Console.ANSI (
  Color (Cyan, Green, Red, Yellow),
  ColorIntensity (Dull),
  ConsoleIntensity (BoldIntensity, NormalIntensity),
  ConsoleLayer (Foreground),
  SGR (SetColor, SetConsoleIntensity, SetDefaultColor),
  setSGRCode,
 )
import System.IO (hIsTerminalDevice, stdout)
import Text.Printf (printf)

import Harness.Base (Puzzle)
import Utils.Text (tshow)

data LogMessage
  = PuzzleStarted Puzzle
  | StepStarted Int Int
  | StepTimedOut NominalDiffTime
  | StepSucceeded NominalDiffTime Text
  | AnswerDisplayed Text
  | SubmissionSucceeded
  | SubmissionRejected Text
  | UnexpectedSubmissionResponse

logMessage :: LogMessage -> IO ()
logMessage message = do
  terminal <- hIsTerminalDevice stdout
  let sgr command = Text.pack $ setSGRCode [command]
      style start end line
        | terminal = sgr start <> line <> sgr end
        | otherwise = line
      colour foreground = style (SetColor Foreground Dull foreground) (SetDefaultColor Foreground)
      bold = style (SetConsoleIntensity BoldIntensity) (SetConsoleIntensity NormalIntensity)
  case message of
    PuzzleStarted puzzle -> Text.putStrLn $ colour Cyan $ tshow puzzle
    StepStarted task step -> Text.putStrLn $ colour Cyan $ "Task " <> tshow task <> " step " <> tshow step
    StepTimedOut elapsed -> Text.putStrLn $ colour Red $ "Timed out " <> showTime elapsed
    StepSucceeded elapsed answer -> do
      Text.putStrLn $ colour Yellow answer
      Text.putStrLn $ colour Green $ "OK " <> showTime elapsed
    AnswerDisplayed answer -> Text.putStrLn $ colour Yellow answer
    SubmissionSucceeded -> Text.putStrLn $ bold $ colour Green "Submitted OK"
    SubmissionRejected response -> do
      Text.putStrLn $ bold $ colour Red "Submitted KO"
      Text.putStrLn $ bold $ colour Red response
    UnexpectedSubmissionResponse -> Text.putStrLn $ bold $ colour Red "Unexpected response:"

showTime :: NominalDiffTime -> Text
showTime elapsed
  | elapsed >= 60 = let (minutes, seconds) = (floor elapsed :: Integer) `divMod` 60 in Text.pack $ printf "%d:%02d" minutes seconds
  | elapsed >= 1 = let seconds = floor elapsed :: Integer in tshow seconds <> "s"
  | otherwise = let ms = floor (elapsed * 1000) :: Integer in tshow ms <> "ms"
