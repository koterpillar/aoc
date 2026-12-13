module Harness.Base (Puzzle(..)) where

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
  toGregorian,
 )
import Data.Void (Void)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException)
import HTMLEntities.Decoder (htmlEncodedText)
import Network.HTTP.Client.Conduit (Request (..))
import Network.HTTP.Simple
import System.Directory (
  createDirectoryIfMissing,
  doesFileExist,
 )
import System.Timeout qualified as Time
import Text.Printf (printf)

data Puzzle = AOC
  { aocYear :: Integer
  , aocDay :: Int
  }
  deriving (Eq, Ord)

instance Show Puzzle where
  show (AOC year day) = "AOC year " <> show year <> ", day " <> show day
