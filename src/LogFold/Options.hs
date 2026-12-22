-- | Command-line options, parsed by a pure function.
module LogFold.Options
  ( Options (..)
  , OutputFormat (..)
  , Command (..)
  , defaults
  , parseArgs
  , usage
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import LogFold.Parser (describeFailure)
import LogFold.Query (Query, parseQuery)

data OutputFormat = AsText | AsJson
  deriving (Eq, Show)

data Options = Options
  { optFiles    :: [FilePath]
  , optQuery    :: Maybe Query
  , optTop      :: Int
  , optFormat   :: OutputFormat
  , optParallel :: Bool
  } deriving (Eq, Show)

data Command = ShowHelp | Run Options
  deriving (Eq, Show)

defaults :: Options
defaults = Options [] Nothing 5 AsText False

-- | Read the arguments one by one, passing the options collected so far.
parseArgs :: [String] -> Either Text Command
parseArgs args
  | any (`elem` ["-h", "--help"]) args = Right ShowHelp
  | otherwise                          = Run <$> go defaults args
  where
    go o []                        = Right o { optFiles = reverse (optFiles o) }
    go o ("--json" : rest)         = go o { optFormat = AsJson } rest
    go o ("--parallel" : rest)     = go o { optParallel = True } rest
    go o ("--where" : q : rest)    = readQuery q >>= \query -> go o { optQuery = Just query } rest
    go o ("--top" : n : rest)      = readTop n >>= \top -> go o { optTop = top } rest
    go _ [flag] | flag `elem` ["--where", "--top"] = Left (T.pack flag <> " needs a value")
    go o (arg : rest)
      | take 2 arg == "--"         = Left ("unknown option " <> T.pack arg)
      | otherwise                  = go o { optFiles = arg : optFiles o } rest

    readQuery q = either (Left . ("bad query, " <>) . describeFailure) Right (parseQuery (T.pack q))
    readTop n   = case readMaybe n of
      Just k | k > 0 -> Right k
      _              -> Left "--top needs a positive number"

usage :: Text
usage = T.unlines
  [ "logfold - summarise web-server and application logs"
  , ""
  , "Usage: logfold [OPTIONS] [FILE...]      (reads standard input without FILE)"
  , ""
  , "  --where QUERY   keep only the entries that match"
  , "  --top N         length of the top lists (default 5)"
  , "  --json          print JSON instead of text"
  , "  --parallel      use several CPU cores (add +RTS -N to choose all)"
  , "  --help          show this text"
  , ""
  , "Query fields: status bytes hour | host path method component message | level"
  , "Operators:    = != < <= > >= | contains startswith | and or not ( )"
  , "Example:      logfold access.log --where 'status >= 500 and path contains \"/api\"'"
  ]
