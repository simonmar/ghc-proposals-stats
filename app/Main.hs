{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Written by Claude Opus 4.6

module Main where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (when, forM_)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, (.:), (.:?), (.!=), (.=)
  , object, withObject, withText, eitherDecodeStrict, encode )
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe, fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  ( UTCTime, Day, parseTimeM, defaultTimeLocale, utctDay, formatTime
  , getCurrentTime, diffUTCTime )
import GHC.Generics (Generic)
import Network.HTTP.Client
  ( httpLbs, newManager, parseRequest, requestHeaders, Manager
  , responseBody, responseHeaders, responseStatus )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import Options.Applicative
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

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
  | Closed
  | Dormant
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
activityLabel SubmittedToCommittee   = "Waiting for shepherd recommendation"
activityLabel ShepherdRecommendation = "Committee discussion"
activityLabel NeedsRevision          = "Needs revision"
activityLabel Rejected               = "Rejected"
activityLabel Accepted               = "Accepted"
activityLabel Implemented            = "Implemented"
activityLabel Closed                 = "Closed"
activityLabel Dormant                = "Dormant"

data ProposalEvent = ProposalEvent
  { peTimestamp :: UTCTime
  , pePrNumber  :: Int
  , peUser      :: Text
  , peActivity  :: Activity
  , peTitle     :: Text
  } deriving (Show, Generic)

instance ToJSON ProposalEvent where
  toJSON pe = object
    [ "timestamp" .= peTimestamp pe
    , "pr_number" .= pePrNumber pe
    , "user"      .= peUser pe
    , "activity"  .= peActivity pe
    , "title"     .= peTitle pe
    ]

instance FromJSON ProposalEvent where
  parseJSON = withObject "ProposalEvent" $ \v -> ProposalEvent
    <$> v .: "timestamp"
    <*> v .: "pr_number"
    <*> v .: "user"
    <*> v .: "activity"
    <*> v .:? "title" .!= ""

-- Authoritative current state of a PR, derived from its GitHub labels
data PRState = PRState
  { psActivity :: Activity
  , psTitle    :: Text
  } deriving (Show, Generic)

instance ToJSON PRState
instance FromJSON PRState

-- Wraps events together with the authoritative current state of each PR
data FetchResult = FetchResult
  { frEvents       :: [ProposalEvent]
  , frCurrentState :: Map Int PRState  -- PR number -> current state
  } deriving (Show, Generic)

instance ToJSON FetchResult where
  toJSON fr = object
    [ "events"        .= frEvents fr
    , "current_state" .= Map.fromList
        [ (T.pack (show k), v) | (k, v) <- Map.toList (frCurrentState fr) ]
    ]

instance FromJSON FetchResult where
  parseJSON = withObject "FetchResult" $ \v -> do
    evts <- v .: "events"
    (cs :: Map Text PRState) <- v .: "current_state"
    let parsed = Map.fromList
          [ (read (T.unpack k), val) | (k, val) <- Map.toList cs ]
    pure $ FetchResult evts parsed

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
labelToActivity "Dormant"                         = Just Dormant
labelToActivity _                                 = Nothing

githubGet :: Manager -> String -> Maybe String -> IO (ByteString, Maybe String)
githubGet mgr url mToken = do
  req <- parseRequest url
  let req' = req { requestHeaders =
        [ ("User-Agent", "ghc-proposals-stats")
        , ("Accept", "application/vnd.github.v3+json")
        ] ++ maybe [] (\t -> [("Authorization", BS8.pack $ "token " ++ t)]) mToken
        }
  resp <- httpLbs req' mgr
  let status = statusCode (responseStatus resp)
      hdrs = responseHeaders resp
      remaining = lookup "X-RateLimit-Remaining" hdrs >>= readMaybe . BS8.unpack :: Maybe Int
      resetTime = lookup "X-RateLimit-Reset" hdrs >>= readMaybe . BS8.unpack :: Maybe Int
  -- Handle rate limiting
  when (status == 403 || status == 429) $ do
    now <- getCurrentTime
    let waitSecs = case resetTime of
          Just rt -> max 1 (rt - round (realToFrac (diffUTCTime now (read "1970-01-01 00:00:00 UTC")) :: Double))
          Nothing -> 60
    hPutStrLn stderr $ "Rate limited. Waiting " ++ show waitSecs ++ " seconds..."
    threadDelay (waitSecs * 1000000)
    -- Retry handled by caller
    error "rate-limited"
  when (status /= 200) $
    error $ "GitHub API error " ++ show status ++ ": " ++ url
  -- Pause if we're running low on rate limit
  case remaining of
    Just n | n < 10 -> do
      hPutStrLn stderr $ "Rate limit low (" ++ show n ++ " remaining), pausing..."
      threadDelay (2 * 1000000)
    _ -> pure ()
  let body = LBS.toStrict (responseBody resp)
      linkHeader = lookup "Link" hdrs
      nextUrl = linkHeader >>= extractNextUrl . BS8.unpack
  pure (body, nextUrl)

-- Parse Link header to find rel="next" URL
extractNextUrl :: String -> Maybe String
extractNextUrl = go . splitOn ','
  where
    go [] = Nothing
    go (part:rest)
      | "rel=\"next\"" `isIn` part = Just (extractAngle part)
      | otherwise = go rest
    isIn needle haystack = needle `elem` words (map replaceSpecial haystack)
    replaceSpecial ';' = ' '
    replaceSpecial c   = c
    extractAngle s =
      let after = drop 1 $ dropWhile (/= '<') s
      in takeWhile (/= '>') after
    splitOn _ [] = []
    splitOn c s  = let (h, t) = break (== c) s
                   in h : case t of
                            []    -> []
                            _:t'  -> splitOn c t'

-- Paginated fetch with retry on rate limit
githubGetAll :: Manager -> String -> Maybe String -> IO [ByteString]
githubGetAll mgr url mToken = go url
  where
    go u = do
      (body, mNext) <- retryOnError u
      case mNext of
        Nothing   -> pure [body]
        Just next -> do
          rest <- go next
          pure (body : rest)
    retryOnError u = do
      result <- try (githubGet mgr u mToken) :: IO (Either SomeException (ByteString, Maybe String))
      case result of
        Right val -> pure val
        Left e -> do
          hPutStrLn stderr $ "Error: " ++ show e ++ "\nRetrying in 5s..."
          threadDelay (5 * 1000000)
          githubGet mgr u mToken

-- ---------------------------------------------------------------------------
-- Fetching proposals
-- ---------------------------------------------------------------------------

data GHPull = GHPull
  { ghpNumber    :: Int
  , ghpCreatedAt :: UTCTime
  , ghpUser      :: Text
  , ghpTitle     :: Text
  , ghpLabels    :: [Text]
  , ghpState     :: Text       -- "open" or "closed"
  , ghpMerged    :: Bool
  } deriving (Show)

instance FromJSON GHPull where
  parseJSON = withObject "GHPull" $ \v -> do
    n <- v .: "number"
    c <- v .: "created_at"
    u <- v .: "user"
    login <- withObject "user" (.: "login") u
    t <- v .: "title"
    lbls <- v .:? "labels" .!= []
    names <- mapM (withObject "label" (.: "name")) lbls
    st <- v .: "state"
    merged <- v .:? "merged_at" .!= (Nothing :: Maybe UTCTime)
    pure $ GHPull n c login t names st (merged /= Nothing)

-- An event from the repo-wide /issues/events endpoint
data IssueEvent = IssueEvent
  { ieEvent     :: Text
  , ieCreatedAt :: UTCTime
  , ieLabel     :: Maybe Text
  , ieActor     :: Maybe Text
  , ieIssueNum  :: Int
  , ieIssueTitle :: Text
  , ieIsPR      :: Bool
  } deriving (Show)

instance FromJSON IssueEvent where
  parseJSON = withObject "IssueEvent" $ \v -> do
    evt <- v .: "event"
    ca  <- v .: "created_at"
    lbl <- do ml <- v .:? "label"
              case ml of
                Nothing -> pure Nothing
                Just l  -> withObject "label" (\lo -> Just <$> lo .: "name") l
    actor <- do ma <- v .:? "actor"
                case ma of
                  Nothing -> pure Nothing
                  Just a  -> withObject "actor" (\ao -> Just <$> ao .: "login") a
    iss <- v .: "issue"
    (issueNum, issueTitle, isPR) <- withObject "issue" (\io -> do
      n <- io .: "number"
      t <- io .: "title"
      (mpr :: Maybe Value) <- io .:? "pull_request"
      pure (n, t, mpr /= Nothing)) iss
    pure $ IssueEvent evt ca lbl actor issueNum issueTitle isPR

fetchAllPRs :: Manager -> Maybe String -> IO [GHPull]
fetchAllPRs mgr mToken = do
  let baseUrl = "https://api.github.com/repos/ghc-proposals/ghc-proposals/pulls?state=all&per_page=100&direction=asc"
  pages <- githubGetAll mgr baseUrl mToken
  let parsed = concatMap (\bs -> case eitherDecodeStrict bs of
                  Right prs -> prs
                  Left err  -> error $ "Failed to parse PRs: " ++ err
              ) pages
  pure parsed

fetchAllIssueEvents :: Manager -> Maybe String -> IO [IssueEvent]
fetchAllIssueEvents mgr mToken = do
  let baseUrl = "https://api.github.com/repos/ghc-proposals/ghc-proposals/issues/events?per_page=100"
  pages <- githubGetAll mgr baseUrl mToken
  let parsed = concatMap (\bs -> case eitherDecodeStrict bs of
                  Right evts -> evts
                  Left _err  -> []
              ) pages
  pure parsed

issueEventToProposalEvent :: IssueEvent -> Maybe ProposalEvent
issueEventToProposalEvent ie
  | not (ieIsPR ie) = Nothing
  | ieEvent ie == "labeled"
  , Just lbl <- ieLabel ie
  , Just act <- labelToActivity lbl
  = Just ProposalEvent
      { peTimestamp = ieCreatedAt ie
      , pePrNumber  = ieIssueNum ie
      , peUser      = fromMaybe "unknown" (ieActor ie)
      , peActivity  = act
      , peTitle     = ieIssueTitle ie
      }
  | ieEvent ie == "closed"
  = Just ProposalEvent
      { peTimestamp = ieCreatedAt ie
      , pePrNumber  = ieIssueNum ie
      , peUser      = fromMaybe "unknown" (ieActor ie)
      , peActivity  = Closed
      , peTitle     = ieIssueTitle ie
      }
  | otherwise = Nothing

fetchAllEvents :: Maybe String -> IO FetchResult
fetchAllEvents mToken = do
  mgr <- newManager tlsManagerSettings
  -- Fetch PR creation events
  hPutStrLn stderr "Fetching all PRs..."
  prs <- fetchAllPRs mgr mToken
  hPutStrLn stderr $ "Found " ++ show (length prs) ++ " PRs"
  let createdEvents = map (\pr -> ProposalEvent
        { peTimestamp = ghpCreatedAt pr
        , pePrNumber  = ghpNumber pr
        , peUser      = ghpUser pr
        , peActivity  = Created
        , peTitle     = ghpTitle pr
        }) prs
  -- Fetch all label events in bulk
  hPutStrLn stderr "Fetching issue events (label changes)..."
  issueEvents <- fetchAllIssueEvents mgr mToken
  hPutStrLn stderr $ "Found " ++ show (length issueEvents) ++ " issue events"
  let labelEvents = mapMaybe issueEventToProposalEvent issueEvents
  hPutStrLn stderr $ "  of which " ++ show (length labelEvents) ++ " are relevant label changes"
  let allEvents = sortBy (comparing peTimestamp) (createdEvents ++ labelEvents)
  -- Compute authoritative current state from each PR's current labels.
  -- We pick the highest-priority (latest in the lifecycle) label.
  -- Closed/merged PRs override any label-based state.
  let prStates = Map.fromList
        [ (ghpNumber pr, PRState (resolveState pr) (ghpTitle pr))
        | pr <- prs
        ]
  pure $ FetchResult allEvents prStates

-- Determine the current state of a PR from its labels and open/closed status
resolveState :: GHPull -> Activity
resolveState pr
  | ghpState pr == "closed" = case labelState of
      -- Closed PRs keep certain terminal states from labels
      Just Accepted    -> Accepted
      Just Implemented -> Implemented
      Just Rejected    -> Rejected
      _                -> Closed
  | otherwise = case labelState of
      Just act -> act
      Nothing  -> Created
  where
    acts = mapMaybe labelToActivity (ghpLabels pr)
    labelState = case sortBy (flip compare) acts of
      (a:_) -> Just a
      []    -> Nothing

-- ---------------------------------------------------------------------------
-- Analysis
-- ---------------------------------------------------------------------------

analyseSince :: Day -> [ProposalEvent] -> Map Activity Int
analyseSince since events =
  let filtered = filter (\e -> utctDay (peTimestamp e) >= since) events
  in foldl (\m e -> Map.insertWith (+) (peActivity e) 1 m) Map.empty filtered

printSummary :: Day -> Map Activity Int -> IO ()
printSummary since counts = do
  putStrLn $ "Proposal activity since " ++ show since ++ ":"
  putStrLn $ replicate 50 '-'
  forM_ [minBound .. maxBound] $ \act -> do
    let n = Map.findWithDefault 0 act counts
    putStrLn $ padRight 40 (activityLabel act) ++ show n
  putStrLn $ replicate 50 '-'

-- Compute current state counts from the authoritative PR state map
currentStateCounts :: Map Int PRState -> Map Activity Int
currentStateCounts prStates =
  Map.foldl' (\m ps -> Map.insertWith (+) (psActivity ps) 1 m) Map.empty prStates

printCurrentStates :: Map Activity Int -> IO ()
printCurrentStates counts = do
  putStrLn $ "Current state of all proposals:"
  putStrLn $ replicate 50 '-'
  forM_ [minBound .. maxBound] $ \act -> do
    let n = Map.findWithDefault 0 act counts
    putStrLn $ padRight 40 (activityLabel act) ++ show n
  putStrLn $ replicate 50 '-'
  putStrLn $ padRight 40 "Total" ++ show (sum $ Map.elems counts)
  putStrLn ""

-- PRs currently in a given state, with days in that state from last event
printProposalsInState :: Day -> Activity -> Map Int PRState -> [ProposalEvent] -> IO ()
printProposalsInState today target prStates allEvents = do
  let inState = [ (prNum, psTitle ps)
                | (prNum, ps) <- Map.toAscList prStates
                , psActivity ps == target ]
  when (not (null inState)) $ do
    putStrLn $ "Proposals currently in '" ++ activityLabel target ++ "' state:"
    putStrLn $ replicate 70 '-'
    -- Find the date of the last event for each PR to compute days in state
    let byPR = Map.fromListWith (++) [(pePrNumber e, [e]) | e <- allEvents]
    let withDays = map (\(prNum, title) ->
          let lastDate = case Map.lookup prNum byPR of
                Just evts -> utctDay (peTimestamp (last (sortBy (comparing peTimestamp) evts)))
                Nothing   -> today
              days = toInteger (fromEnum today - fromEnum lastDate)
          in (prNum, title, days)
          ) inState
    forM_ (sortBy (comparing (\(_,_,d) -> negate d)) withDays) $ \(prNum, title, days) -> do
      putStrLn $ padRight 8 ("PR #" ++ show prNum)
              ++ padRight 50 (T.unpack title)
              ++ show days ++ " days"
    putStrLn ""

-- Group events by PR, showing transitions with days elapsed
printVerbose :: Day -> [ProposalEvent] -> IO ()
printVerbose since allEvents = do
  putStrLn ""
  -- Group all events by PR number
  let byPR = Map.fromListWith (++) [(pePrNumber e, [e]) | e <- allEvents]
  -- For each PR, find if it has any activity since the given date
  let activePRs = Map.filter (any (\e -> utctDay (peTimestamp e) >= since)) byPR
  forM_ (Map.toAscList activePRs) $ \(prNum, evts) -> do
    let sorted = sortBy (comparing peTimestamp) evts
        title = case sorted of
          (e:_) -> peTitle e
          []    -> ""
    putStrLn $ "PR #" ++ show prNum ++ ": " ++ T.unpack title
    printTransitions since sorted
    putStrLn ""

printTransitions :: Day -> [ProposalEvent] -> IO ()
printTransitions since evts = go Nothing evts
  where
    go _ [] = pure ()
    go mPrev (e:rest) = do
      let date = formatDay (utctDay (peTimestamp e))
          days = case mPrev of
            Nothing -> ""
            Just prev ->
              let d = diffDays (utctDay (peTimestamp e)) (utctDay (peTimestamp prev))
              in " (+" ++ show d ++ " days)"
          marker = if utctDay (peTimestamp e) >= since then "  " else "  · "
          line = marker ++ date ++ "  "
              ++ padRight 40 (activityLabel (peActivity e))
              ++ "by " ++ T.unpack (peUser e) ++ days
      putStrLn line
      go (Just e) rest

diffDays :: Day -> Day -> Integer
diffDays a b = toInteger (fromEnum a - fromEnum b)

formatDay :: Day -> String
formatDay = formatTime defaultTimeLocale "%Y-%m-%d"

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
      result <- fetchAllEvents mToken
      LBS.writeFile outFile (encode result)
      hPutStrLn stderr $ "Wrote " ++ show (length (frEvents result)) ++ " events to " ++ outFile

    Analyse inFile since -> do
      exists <- doesFileExist inFile
      when (not exists) $
        error $ "File not found: " ++ inFile
      bs <- BS.readFile inFile
      case eitherDecodeStrict bs of
        Left err -> error $ "Failed to parse " ++ inFile ++ ": " ++ err
        Right result -> do
          let events = frEvents result
              prStates = frCurrentState result
          today <- fmap utctDay getCurrentTime
          printCurrentStates (currentStateCounts prStates)
          printProposalsInState today SubmittedToCommittee prStates events
          printProposalsInState today ShepherdRecommendation prStates events
          let counts = analyseSince since events
          printSummary since counts
          printVerbose since events
