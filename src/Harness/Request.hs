module Harness.Request (ExampleScraper (..), Answer (..), getExample, getInput, getAnswer, submitAnswer) where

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
import System.FilePath (takeDirectory)
import System.IO (isEOF)
import System.Timeout qualified as Time
import Text.Printf (printf)

import Harness.Base
import Harness.Log
import Miniparse
import Utils

-- | https://www.reddit.com/r/adventofcode/comments/z9dhtd/please_include_your_contact_info_in_the_useragent/
userAgent :: Text
userAgent = "github.com/koterpillar/aoc by a@koterpillar.com"

baseURL :: Puzzle -> Text
baseURL (AOC year day) =
  "https://adventofcode.com/" <> tshow year <> "/day/" <> tshow day

baseRequest :: Puzzle -> Text -> IO Request
baseRequest puzzle path =
  parseRequestThrow $ Text.unpack $ baseURL puzzle <> path

readIfExists :: Text -> IO (Maybe Text)
readIfExists fileName = do
  let fileName' = Text.unpack fileName
  exists <- doesFileExist fileName'
  if exists
    then Just <$> Text.readFile fileName'
    else pure Nothing

readSession :: IO (Maybe Text)
readSession = fmap ttrim <$> readIfExists ".session-cookie"

addHeader :: String -> Text -> Request -> Request
addHeader name value request =
  request
    { requestHeaders =
        (fromString name, Text.encodeUtf8 value) : requestHeaders request
    }

aocRequest :: Puzzle -> Text -> IO Text
aocRequest puzzle path = baseRequest puzzle path >>= aocRequest'

aocRequest' :: Request -> IO Text
aocRequest' request = do
  session <- readSession
  let request' =
        addHeader "User-Agent" userAgent $
          foldr (addHeader "Cookie" . ("session=" <>)) request session
  response <- getResponseBody <$> httpBS request'
  pure $ Text.decodeUtf8 response

fromMaybeIO :: IO a -> Maybe a -> IO a
fromMaybeIO = flip maybe pure

class CacheFileName a where
  cacheFileName :: a -> Text

cacheDir :: Puzzle -> Text
cacheDir (AOC year day) = tshow year <> "/" <> tshow day

withCacheFile' ::
  CacheFileName a => Puzzle -> a -> (Maybe Text -> IO Text) -> IO Text
withCacheFile' puzzle cacheKey action = do
  let fileName = ".cache/" <> cacheDir puzzle <> "/" <> cacheFileName cacheKey
  cached <- readIfExists fileName
  result <- action cached
  when (Just result /= cached) $ do
    let fileName' = Text.unpack fileName
    createDirectoryIfMissing True $ takeDirectory fileName'
    Text.writeFile fileName' result
  pure result

withCacheFile :: CacheFileName a => Puzzle -> a -> IO Text -> IO Text
withCacheFile puzzle cacheKey = withCacheFile' puzzle cacheKey . fromMaybeIO

dropAfterAll :: Text -> Text -> [Text]
dropAfterAll marker =
  map (Text.drop (Text.length marker) . snd) . Text.breakOnAll marker

dropBefore :: Text -> Text -> Text
dropBefore marker contents =
  case Text.breakOn marker contents of
    (result, rest)
      | Text.null rest ->
          error $
            "Could not find marker: "
              <> Text.unpack marker
              <> " in contents: "
              <> Text.unpack contents
      | otherwise -> result

htmlDecode :: Text -> Text
htmlDecode = LazyText.toStrict . LazyText.toLazyText . htmlEncodedText

removeTags :: Text -> Text
removeTags = Text.replace "<em>" "" . Text.replace "</em>" ""

codeBlockBegin :: Text
codeBlockBegin = "<pre><code>"

codeBlockEnd :: Text
codeBlockEnd = "</code></pre>"

codeBlocks :: Text -> [Text]
codeBlocks =
  map (removeTags . htmlDecode . dropBefore codeBlockEnd)
    . dropAfterAll codeBlockBegin

inlineCode :: Text -> [Text]
inlineCode =
  filter ((<) 10 . Text.length)
    . map (removeTags . htmlDecode . dropBefore exampleEnd)
    . dropAfterAll inlineCodeBegin
    . Text.replace codeBlockBegin ""
 where
  inlineCodeBegin = "<code>"
  exampleEnd = "</code>"

answerBegin :: Text
answerBegin = "<p>Your puzzle answer was <code>"

answerEnd :: Text
answerEnd = "</code>"

answers :: Text -> [Text]
answers = map (dropBefore answerEnd) . dropAfterAll answerBegin

data ExampleScraper
  = ShowExamples
  | CodeBlock Int
  | LastCodeBlock
  | InlineCode Int
  | LastInlineCode
  | Inline Text
  deriving (Show)

instance CacheFileName ExampleScraper where
  cacheFileName = ("example-" <>) . Text.replace " " "-" . terase "\"" . tshow

getExample :: Puzzle -> ExampleScraper -> IO Text
getExample _ (Inline text) = pure text
getExample puzzle scraper =
  withCacheFile puzzle scraper $ do
    page <- aocRequest puzzle ""
    pure $! selectExample scraper page

showExamples :: Text -> Text
showExamples page =
  Text.unlines $ "Examples found:" : codeBlocksMsg ++ inlineCodeMsg
 where
  codeBlocksMsg = labelExamples "CodeBlock" $ codeBlocks page
  inlineCodeMsg = labelExamples "InlineCode" $ inlineCode page
  labelExamples itemName =
    zipWith
      (\i e -> "--- " <> itemName <> " " <> tshow i <> " ---\n" <> e)
      [0 ..]

selectExample :: ExampleScraper -> Text -> Text
selectExample ShowExamples = terror . showExamples
selectExample (CodeBlock n) = indexE "code blocks" n . codeBlocks
selectExample LastCodeBlock = last . codeBlocks
selectExample (InlineCode n) = indexE "inline code" n . inlineCode
selectExample LastInlineCode = last . inlineCode
selectExample (Inline text) = const text

newtype Answer = Answer
  { answerPart :: Int
  }
  deriving (Eq, Ord)

instance Show Answer where
  show (Answer part) = "Answer part " <> show part

instance CacheFileName Answer where
  cacheFileName (Answer part) = "answer-" <> tshow part

getAnswer :: Puzzle -> Answer -> IO (Maybe Text)
getAnswer puzzle answer =
  discardEmpty <$> withCacheFile' puzzle answer fetchAnswer
 where
  fetchAnswer = fromMaybeIO fetchAnswer' . ((=<<) discardEmpty)
  fetchAnswer' = do
    page <- aocRequest puzzle ""
    let as = answers page
    let a = fromMaybe mempty $ as !? pred (answerPart answer)
    pure $! a
  discardEmpty t
    | Text.null t = Nothing
    | otherwise = Just t

newtype Tried = Tried
  { triedPart :: Int
  }
  deriving (Eq, Ord, Show)

instance CacheFileName Tried where
  cacheFileName (Tried part) = "tried-" <> tshow part

submissionResult :: Text -> Text
submissionResult =
  dropBefore "</article>" . headE "submissionResult" . dropAfterAll "<article>"

submitAnswer :: Puzzle -> Answer -> Text -> IO ()
submitAnswer puzzle (Answer part) result =
  void $ withCacheFile' puzzle (Tried part) go
 where
  fromCache = maybe Set.empty (Set.fromList . Text.lines)
  toCache = Text.unlines . Set.toList
  go maybeTried = do
    let tried = fromCache maybeTried
    if Set.member result tried
      then terror "Answer already tried."
      else do
        resp <- postAnswer
        case resp of
          True -> pure $ toCache tried
          False -> pure $ toCache $ Set.insert result tried
  postAnswer = do
    request' <- parseRequestThrow (Text.unpack $ baseURL puzzle <> "/answer")
    let request =
          request'
            & setRequestBodyURLEncoded
              [ ("level", Text.encodeUtf8 $ tshow part)
              , ("answer", Text.encodeUtf8 result)
              ]
    page <- aocRequest' request
    if Text.isInfixOf "That's the right answer" page
      then do
        logMessage SubmissionSucceeded
        pure True
      else
        if Text.isInfixOf "That's not the right answer" page
          then do
            logMessage $ SubmissionRejected (submissionResult page)
            -- FIXME: Error after this
            pure False
          else do
            logMessage UnexpectedSubmissionResponse
            terror $ submissionResult page

currentYear :: IO Integer
currentYear = do
  (y, _, _) <- toGregorian . utctDay <$> getCurrentTime
  pure y

data Input
  = Input
  deriving (Eq, Ord, Show)

instance CacheFileName Input where
  cacheFileName Input = "input"

getInput :: Puzzle -> IO Text
getInput puzzle = withCacheFile puzzle Input $ aocRequest puzzle "/input"
