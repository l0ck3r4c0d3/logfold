-- | Rules that look for problems in a finished 'Summary'.
module LogFold.Rules
  ( Alert (..)
  , Severity (..)
  , Rule
  , Thresholds (..)
  , defaultThresholds
  , evaluate
  , rules
  , Incident (..)
  , incidents
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)

import LogFold.Stats

data Severity = Notice | Warning | Critical
  deriving (Eq, Ord, Show)

data Alert = Alert
  { alertSeverity :: !Severity
  , alertTitle    :: !Text
  , alertDetail   :: !Text
  } deriving (Eq, Show)

-- | A rule is just a function. Functions that return a monoid are themselves a
-- monoid, so @mconcat@ turns a list of rules into one rule.
type Rule = Summary -> [Alert]

data Thresholds = Thresholds
  { burstFailures :: !Int     -- ^ failures in one minute that count as a burst
  , burstShare    :: !Double  -- ^ and the share of that minute's entries
  , refusedLimit  :: !Int     -- ^ 401/403 answers to one client
  , missingLimit  :: !Int     -- ^ 404 answers to one client
  , clientShare   :: !Double  -- ^ and the share of that client's requests
  , malformedRate :: !Double  -- ^ share of lines that cannot be read
  } deriving (Eq, Show)

defaultThresholds :: Thresholds
defaultThresholds = Thresholds 10 0.2 30 50 0.5 0.01

-- | Apply all rules; the most severe alerts come first.
evaluate :: Thresholds -> Rule
evaluate t = sortOn (Down . alertSeverity) . mconcat (rules t)

rules :: Thresholds -> [Rule]
rules t =
  [ failureBursts t
  , perClient t (refusedLimit t) hRefused Critical "Possible password guessing" "refused requests (401/403)"
  , perClient t (missingLimit t) hNotFound Warning "Possible scanning" "requests for missing pages (404)"
  , unreadableInput t
  ]

failureBursts :: Thresholds -> Rule
failureBursts t = map alert . incidents t
  where
    alert (Incident from to n) = Alert Critical "Failure burst" $
      T.pack (show n) <> " failures from " <> clock "%F %H:%M" from <> " to " <> clock "%H:%M" to <> " UTC"
    clock f = T.pack . formatTime defaultTimeLocale f

-- | The share matters as much as the number: on a busy site ordinary clients
-- also collect many 404 answers, but these are a small part of their requests.
perClient :: Thresholds -> Int -> (HostTraffic -> Int) -> Severity -> Text -> Text -> Rule
perClient t limit measure severity title what s =
  [ Alert severity title (host <> ": " <> T.pack (show (measure h)) <> " " <> what)
  | (host, h) <- topBy measure maxBound (sHosts s)
  , measure h >= limit
  , fromIntegral (measure h) >= clientShare t * fromIntegral (hHits h)
  ]

unreadableInput :: Thresholds -> Rule
unreadableInput t s =
  [ Alert Notice "Unreadable lines" (T.pack (show (sMalformed s)) <> " of " <> T.pack (show total) <> " lines")
  | total > 0
  , fromIntegral (sMalformed s) / fromIntegral total >= malformedRate t
  ]
  where total = sMalformed s + sSkipped s + tHits (sTotal s)

-- | A period of consecutive bad minutes: its start, its end, all failures.
data Incident = Incident !UTCTime !UTCTime !Int
  deriving (Eq, Show)

-- | Find the bad minutes and join the neighbours into incidents.
incidents :: Thresholds -> Summary -> [Incident]
incidents t = map toIncident . foldr join [] . filter (bad . snd) . Map.toAscList . getCounts . sMinutes
  where
    bad m = tFailures m >= burstFailures t
         && fromIntegral (tFailures m) >= burstShare t * fromIntegral (tHits m)

    join (m, tr) ((from, to, n) : later) | next m == from = (m, to, tFailures tr + n) : later
    join (m, tr) later                                    = (m, m, tFailures tr) : later

    next (Minute m) = Minute (m + 1)
    toIncident (from, to, n) = Incident (minuteStart from) (minuteStart (next to)) n
