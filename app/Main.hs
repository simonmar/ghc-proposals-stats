{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Main where

import Control.Monad (when, forM_)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), (.:), (.:?), (.=)
  , object, withObject, withText, eitherDecodeStrict, encode )
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortBy, isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe, fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  ( UTCTime, Day, parseTimeM, defaultTimeLocale, utctDay )
import GHC.Generics (Generic)
import Network.HTTP.Client
  ( httpLbs, newManager, parseRequest, requestHeaders
  , responseBody, responseHeaders, responseStatus )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import Options.Applicative
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)

-- ---------------------------------------------------------------------------
-- Data types
-- ---------------------------------------------------------------------------

data Activity
  = Created
  | SubmittedToCommittee
  | ShepherdRecommendation
  | NeedsRevision
  | Rejected
  | Accepted
  | Implemented
  deriving (Show, Read, Eq, Ord, Generic, Enum, Bounded)

instance ToJSON Activity where
  toJSON a = toJSON (show a)

instance FromJSON Activity where
  parseJSON = withText "Activity" $ \t ->
    case reads (T.unpack t) of
      [(a, "")] -> pure a
      _         -> fail $ "Unknown activity: " ++ T.unpack t

activityLabel :: Activity -> String
activityLabel Created                = "Created"
activityLabel SubmittedToCommittee   = "Submitted to committee"
activityLabel ShepherdRecommendation = "Shepherd recommendation"
activityLabel NeedsRevision          = "Needs revision"
activityLabel Rejected               = "Rejected"
activityLabel Accepted               = "Accepted"
activityLabel Implemented            = "Implemented"

data ProposalEvent = ProposalEvent
  { peTimestamp :: UTCTime
  , pePrNumber  :: Int
  , peUser      :: Text
  , peActivity  :: Activity
  } deriving (Show, Generic)

instance ToJSON ProposalEvent where
  toJSON pe = object
    [ "timestamp" .= peTimestamp pe
    , "pr_number" .= pePrNumber pe
    , "user"      .= peUser pe
    , "activity"  .= peActivity pe
    ]

instance FromJSON ProposalEvent where
  parseJSON = withObject "ProposalEvent" $ \v -> ProposalEvent
    <$> v .: "timestamp"
    <*> v .: "pr_number"
    <*> v .: "user"
    <*> v .: "activity"

-- ---------------------------------------------------------------------------
-- GitHub API
-- ---------------------------------------------------------------------------

labelToActivity :: Text -> Maybe Activity
labelToActivity "Pending shepherd recommendation" = Just SubmittedToCommittee
labelToActivity "Pending committee review"        = Just ShepherdRecommendation
labelToActivity "Needs revision"                  = Just NeedsRevision
labelToActivity "Rejected"                        = Just Rejected
labelToActivity "Accepted"                        = Just Accepted
labelToActivity "Implemented"                     = Just Implemented
labelToActivity _                                 = Nothing

githubGet :: String -> Maybe String -> IO (ByteString, Maybe String)
githubGet url mToken = do
  mgr <- newManager tlsManagerSettings
  req <- parseRequest url
  let req' = req { requestHeaders =
        [ ("User-Agent", "ghc-proposals-stats")
        , ("Accept", "application/vnd.github.v3+json")
        ] ++ maybe [] (\t -> [("Authorization", BS8.pack $ "token " ++ t)]) mToken
        }
  resp <- httpLbs req' mgr
  let status = statusCode (responseStatus resp)
  when (status /= 200) $
    error $ "GitHub API error " ++ show status ++ ": " ++ url
  let body = LBS.toStrict (responseBody resp)
      linkHeader = lookup "Link" (responseHeaders resp)
      nextUrl = linkHeader >>= parseNextLink . BS8.unpack
  pure (body, nextUrl)

parseNextLink :: String -> Maybe String
parseNextLink s = case break (isPrefixOf "rel=\"next\"") (tails' s) of
  (_, [])    -> Nothing
  (_, _:_) ->
    let before = reverse $ takeWhile (/= '<') $ reverse $ takeWhile (/= '>') s'
    in Just before
  where
    tails' [] = []
    tails' xs = xs : tails' (tail xs)
    -- find the URL before rel="next"
    s' = extractNextUrl s

extractNextUrl :: String -> String
extractNextUrl s = go (words s)
  where
    go [] = ""
    go [_] = ""
    go (u : r : rest)
      | "rel=\"next\"" `isPrefixOf` r = filter (\c -> c /= '<' && c /= '>' && c /= ';') u
      | otherwise = go (r : rest)

-- Paginated fetch of all results
githubGetAll :: String -> Maybe String -> IO [ByteString]
githubGetAll url mToken = go url
  where
    go u = do
      (body, mNext) <- githubGet u mToken
      case mNext of
        Nothing   -> pure [body]
        Just next -> do
          rest <- go next
          pure (body : rest)

-- ---------------------------------------------------------------------------
-- Fetching proposals
-- ---------------------------------------------------------------------------

data GHPull = GHPull
  { ghpNumber    :: Int
  , ghpCreatedAt :: UTCTime
  , ghpUser      :: Text
  } deriving (Show)

instance FromJSON GHPull where
  parseJSON = withObject "GHPull" $ \v -> do
    n <- v .: "number"
    c <- v .: "created_at"
    u <- v .: "user"
    login <- withObject "user" (.: "login") u
    pure $ GHPull n c login

data TimelineEvent = TimelineEvent
  { teEvent     :: Text
  , teCreatedAt :: Maybe UTCTime
  , teLabel     :: Maybe Text
  , teActor     :: Maybe Text
  } deriving (Show)

instance FromJSON TimelineEvent where
  parseJSON = withObject "TimelineEvent" $ \v -> TimelineEvent
    <$> v .: "event"
    <*> v .:? "created_at"
    <*> (do ml <- v .:? "label"
            case ml of
              Nothing -> pure Nothing
              Just l  -> withObject "label" (\lo -> Just <$> lo .: "name") l)
    <*> (do ma <- v .:? "actor"
            case ma of
              Nothing -> pure Nothing
              Just a  -> withObject "actor" (\ao -> Just <$> ao .: "login") a)

fetchAllPRs :: Maybe String -> IO [GHPull]
fetchAllPRs mToken = do
  let baseUrl = "https://api.github.com/repos/ghc-proposals/ghc-proposals/pulls?state=all&per_page=100&direction=asc"
  pages <- githubGetAll baseUrl mToken
  let parsed = concatMap (\bs -> case eitherDecodeStrict bs of
                  Right prs -> prs
                  Left err  -> error $ "Failed to parse PRs: " ++ err
              ) pages
  pure parsed

fetchTimeline :: Int -> Maybe String -> IO [TimelineEvent]
fetchTimeline prNum mToken = do
  let baseUrl = "https://api.github.com/repos/ghc-proposals/ghc-proposals/issues/"
              ++ show prNum ++ "/timeline?per_page=100"
  pages <- githubGetAll baseUrl mToken
  let parsed = concatMap (\bs -> case eitherDecodeStrict bs of
                  Right evts -> evts
                  Left _err  -> []
              ) pages
  pure parsed

timelineToEvents :: Int -> [TimelineEvent] -> [ProposalEvent]
timelineToEvents prNum = mapMaybe convert
  where
    convert te
      | teEvent te == "labeled"
      , Just lbl  <- teLabel te
      , Just act  <- labelToActivity lbl
      , Just ts   <- teCreatedAt te
      = Just ProposalEvent
          { peTimestamp = ts
          , pePrNumber  = prNum
          , peUser      = fromMaybe "unknown" (teActor te)
          , peActivity  = act
          }
      | otherwise = Nothing

fetchAllEvents :: Maybe String -> IO [ProposalEvent]
fetchAllEvents mToken = do
  hPutStrLn stderr "Fetching all PRs..."
  prs <- fetchAllPRs mToken
  hPutStrLn stderr $ "Found " ++ show (length prs) ++ " PRs"
  let total = length prs
  events <- fmap concat $ mapM (\(i, pr) -> do
    when (i `mod` 50 == 0) $
      hPutStrLn stderr $ "  Processing PR " ++ show i ++ "/" ++ show total
    let created = ProposalEvent
          { peTimestamp = ghpCreatedAt pr
          , pePrNumber  = ghpNumber pr
          , peUser      = ghpUser pr
          , peActivity  = Created
          }
    timeline <- fetchTimeline (ghpNumber pr) mToken
    let labelEvents = timelineToEvents (ghpNumber pr) timeline
    pure (created : labelEvents)
    ) (zip [1::Int ..] prs)
  let sorted = sortBy (comparing peTimestamp) events
  pure sorted

-- ---------------------------------------------------------------------------
-- Analysis
-- ---------------------------------------------------------------------------

analyseSince :: Day -> [ProposalEvent] -> Map Activity Int
analyseSince since events =
  let filtered = filter (\e -> utctDay (peTimestamp e) >= since) events
  in foldl (\m e -> Map.insertWith (+) (peActivity e) 1 m) Map.empty filtered

printAnalysis :: Day -> Map Activity Int -> IO ()
printAnalysis since counts = do
  putStrLn $ "Proposal activity since " ++ show since ++ ":"
  putStrLn $ replicate 50 '-'
  forM_ [minBound .. maxBound] $ \act -> do
    let n = Map.findWithDefault 0 act counts
    putStrLn $ padRight 30 (activityLabel act) ++ show n
  putStrLn $ replicate 50 '-'
  putStrLn $ padRight 30 "Total" ++ show (sum $ Map.elems counts)

padRight :: Int -> String -> String
padRight n s = s ++ replicate (max 0 (n - length s)) ' '

-- ---------------------------------------------------------------------------
-- CLI
-- ---------------------------------------------------------------------------

data Command
  = Fetch  { fetchOutput :: FilePath }
  | Analyse { analyseInput :: FilePath, analyseSinceDate :: Day }

commandParser :: Parser Command
commandParser = subparser
  ( command "fetch" (info fetchParser (progDesc "Fetch proposal events from GitHub"))
  <> command "analyse" (info analyseParser (progDesc "Analyse proposal events"))
  <> command "analyze" (info analyseParser (progDesc "Analyse proposal events"))
  )

fetchParser :: Parser Command
fetchParser = Fetch
  <$> strOption
    ( long "output" <> short 'o' <> metavar "FILE"
    <> value "events.json" <> showDefault
    <> help "Output JSON file" )

analyseParser :: Parser Command
analyseParser = Analyse
  <$> strOption
    ( long "input" <> short 'i' <> metavar "FILE"
    <> value "events.json" <> showDefault
    <> help "Input JSON file" )
  <*> option (maybeReader parseDay)
    ( long "since" <> short 's' <> metavar "YYYY-MM-DD"
    <> help "Count events since this date" )

parseDay :: String -> Maybe Day
parseDay = parseTimeM True defaultTimeLocale "%Y-%m-%d"

main :: IO ()
main = do
  cmd <- execParser (info (commandParser <**> helper)
    (fullDesc <> progDesc "GHC Proposals activity tracker"))
  case cmd of
    Fetch outFile -> do
      mToken <- lookupEnv "GITHUB_TOKEN"
      when (mToken == Nothing) $
        hPutStrLn stderr "Warning: GITHUB_TOKEN not set; API rate limits will be very low"
      events <- fetchAllEvents mToken
      LBS.writeFile outFile (encode events)
      hPutStrLn stderr $ "Wrote " ++ show (length events) ++ " events to " ++ outFile

    Analyse inFile since -> do
      exists <- doesFileExist inFile
      when (not exists) $
        error $ "File not found: " ++ inFile
      bs <- BS.readFile inFile
      case eitherDecodeStrict bs of
        Left err -> error $ "Failed to parse " ++ inFile ++ ": " ++ err
        Right events -> do
          let counts = analyseSince since events
          printAnalysis since counts
