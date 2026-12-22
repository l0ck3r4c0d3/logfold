-- | The domain model: what a log entry is, independent of its text format.
module LogFold.Types
  ( Entry (..)
  , AccessEntry (..)
  , AppEntry (..)
  , Method (..)
  , Level (..)
  , entryTime
  , isFailure
  , methodName
  , levelName
  , normalisePath
  ) where

import Data.Char (isDigit, isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

-- | Every line is one of two kinds. A function over 'Entry' has to handle
-- both, and the compiler checks that it does.
data Entry
  = Access AccessEntry
  | App AppEntry
  deriving (Eq, Show)

data AccessEntry = AccessEntry
  { aHost   :: !Text
  , aTime   :: !UTCTime
  , aMethod :: !Method
  , aPath   :: !Text
  , aStatus :: !Int
  , aBytes  :: !Int
  } deriving (Eq, Show)

data AppEntry = AppEntry
  { pTime      :: !UTCTime
  , pLevel     :: !Level
  , pComponent :: !Text
  , pMessage   :: !Text
  } deriving (Eq, Show)

data Method = GET | HEAD | POST | PUT | PATCH | DELETE | OPTIONS | Other
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The order of the constructors is the order of severity.
data Level = DEBUG | INFO | WARN | ERROR | FATAL
  deriving (Eq, Ord, Show, Enum, Bounded)

entryTime :: Entry -> UTCTime
entryTime (Access a) = aTime a
entryTime (App p)    = pTime p

-- | Server-side failures: HTTP 5xx, or level ERROR and above.
isFailure :: Entry -> Bool
isFailure (Access a) = aStatus a >= 500
isFailure (App p)    = pLevel p >= ERROR

methodName :: Method -> Text
methodName = T.pack . show

levelName :: Level -> Text
levelName = T.pack . show

-- | Drop the query string and replace identifiers, so that @/orders/17?x=1@
-- and @/orders/42@ are counted as the same route, @/orders/:id@.
normalisePath :: Text -> Text
normalisePath = T.intercalate "/" . map collapse . T.splitOn "/" . T.takeWhile (/= '?')
  where
    collapse segment
      | isNumber segment || isUuid segment = ":id"
      | otherwise                          = segment
    isNumber s = not (T.null s) && T.all isDigit s
    isUuid s   = map T.length (T.splitOn "-" s) == [8, 4, 4, 4, 12]
              && T.all (\c -> isHexDigit c || c == '-') s
