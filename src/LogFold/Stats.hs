-- | Statistics as a monoid.
--
-- One line gives a tiny 'Summary', and summaries are combined with '<>'.
-- Because '<>' is associative, the lines can be split between files or CPU
-- cores in any way, and the combined result is the same.
module LogFold.Stats
  ( Summary (..)
  , Span (..)
  , Counts (..)
  , Traffic (..)
  , HostTraffic (..)
  , Minute (..)
  , minuteOf
  , minuteStart
  , digest
  , analyse
  , analyseParallel
  , topBy
  , perHour
  ) where

import Data.Foldable (foldMap', foldl')
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, diffUTCTime)
import GHC.Conc (par)

import LogFold.Format (Line (..), parseLine)
import LogFold.Parser (Failure)
import LogFold.Types

-- Building blocks ------------------------------------------------------------

-- | A map whose values are added up when keys meet. The 'Monoid' of a plain
-- 'Map' keeps the left value and drops the right one, hence the newtype.
newtype Counts k v = Counts { getCounts :: Map k v }
  deriving (Eq, Show)

instance (Ord k, Semigroup v) => Semigroup (Counts k v) where
  Counts a <> Counts b = Counts (Map.unionWith (<>) a b)

instance (Ord k, Semigroup v) => Monoid (Counts k v) where
  mempty = Counts Map.empty

one :: k -> v -> Counts k v
one k v = Counts (Map.singleton k v)

-- | How many entries there were, how many of them failed, and their size.
data Traffic = Traffic
  { tHits     :: !Int
  , tFailures :: !Int
  , tBytes    :: !Int
  } deriving (Eq, Show)

instance Semigroup Traffic where
  Traffic a b c <> Traffic a' b' c' = Traffic (a + a') (b + b') (c + c')

instance Monoid Traffic where
  mempty = Traffic 0 0 0

-- | What one client did. Refused means 401 or 403.
data HostTraffic = HostTraffic
  { hHits     :: !Int
  , hRefused  :: !Int
  , hNotFound :: !Int
  } deriving (Eq, Show)

instance Semigroup HostTraffic where
  HostTraffic a b c <> HostTraffic a' b' c' = HostTraffic (a + a') (b + b') (c + c')

-- | The time covered by the log.
data Span = NoSpan | Span !UTCTime !UTCTime
  deriving (Eq, Show)

instance Semigroup Span where
  NoSpan   <> s          = s
  s        <> NoSpan     = s
  Span a b <> Span a' b' = Span (min a a') (max b b')

instance Monoid Span where
  mempty = NoSpan

-- | Minutes since 1970-01-01 00:00 UTC.
newtype Minute = Minute Int
  deriving (Eq, Ord, Show)

minuteOf :: UTCTime -> Minute
minuteOf t = Minute (floor (diffUTCTime t epoch) `div` 60)

minuteStart :: Minute -> UTCTime
minuteStart (Minute m) = addUTCTime (fromIntegral m * 60) epoch

epoch :: UTCTime
epoch = UTCTime (toEnum 40587) 0

-- The summary ----------------------------------------------------------------

data Summary = Summary
  { sTotal      :: !Traffic
  , sSkipped    :: !Int                           -- ^ rejected by the filter
  , sMalformed  :: !Int
  , sSamples    :: ![(Int, Failure)]              -- ^ the first few bad lines
  , sSpan       :: !Span
  , sStatuses   :: !(Counts Int Traffic)
  , sLevels     :: !(Counts Level Traffic)
  , sRoutes     :: !(Counts (Method, Text) Traffic)
  , sComponents :: !(Counts Text Traffic)
  , sHosts      :: !(Counts Text HostTraffic)
  , sMinutes    :: !(Counts Minute Traffic)
  } deriving (Eq, Show)

instance Semigroup Summary where
  a <> b = Summary
    { sTotal      = sTotal a      <> sTotal b
    , sSkipped    = sSkipped a    +  sSkipped b
    , sMalformed  = sMalformed a  +  sMalformed b
    , sSamples    = firstFew (sSamples a) (sSamples b)
    , sSpan       = sSpan a       <> sSpan b
    , sStatuses   = sStatuses a   <> sStatuses b
    , sLevels     = sLevels a     <> sLevels b
    , sRoutes     = sRoutes a     <> sRoutes b
    , sComponents = sComponents a <> sComponents b
    , sHosts      = sHosts a      <> sHosts b
    , sMinutes    = sMinutes a    <> sMinutes b
    }

instance Monoid Summary where
  mempty = Summary mempty 0 0 [] mempty mempty mempty mempty mempty mempty mempty

-- | At most five samples. The list is evaluated to its end at once: a lazy
-- 'take' would keep a reference to every bad line of the file.
firstFew :: [a] -> [a] -> [a]
firstFew a b = length kept `seq` kept
  where kept = take 5 (a ++ b)

-- | The summary of a single line.
digest :: (Entry -> Bool) -> Line -> Summary
digest keep line = case line of
  Malformed number _ failure -> mempty { sMalformed = 1, sSamples = [(number, failure)] }
  Parsed e
    | not (keep e) -> mempty { sSkipped = 1 }
    | otherwise    -> describe e (common e)

common :: Entry -> Summary
common e = mempty
  { sTotal   = traffic e
  , sSpan    = Span (entryTime e) (entryTime e)
  , sMinutes = one (minuteOf (entryTime e)) (traffic e)
  }

-- | Add what is specific to each kind of entry. 'T.copy' matters here: a piece
-- of 'Text' shares memory with the line it was cut from, so without the copy
-- one map key would keep a whole line alive.
describe :: Entry -> Summary -> Summary
describe e base = case e of
  Access a -> base
    { sStatuses = one (aStatus a) (traffic e)
    , sRoutes   = one (aMethod a, T.copy (normalisePath (aPath a))) (traffic e)
    , sHosts    = one (T.copy (aHost a)) (hostTraffic (aStatus a))
    }
  App p -> base
    { sLevels     = one (pLevel p) (traffic e)
    , sComponents = one (T.copy (pComponent p)) (traffic e)
    }

traffic :: Entry -> Traffic
traffic e = Traffic 1 (fromEnum (isFailure e)) size
  where size = case e of
          Access a -> aBytes a
          App _    -> 0

hostTraffic :: Int -> HostTraffic
hostTraffic status = HostTraffic 1 (fromEnum (status `elem` [401, 403])) (fromEnum (status == 404))

-- Folding a whole log --------------------------------------------------------

-- | The core of the program: parse each numbered line, digest it, add it up.
analyse :: (Entry -> Bool) -> [(Int, Text)] -> Summary
analyse keep = foldMap' (digest keep . uncurry parseLine)

-- | The same result, with chunks of lines summarised on several CPU cores.
analyseParallel :: (Entry -> Bool) -> [(Int, Text)] -> Summary
analyseParallel keep =
  foldl' (<>) mempty . evaluateAhead 16 . map (analyse keep) . chunksOf 2000

-- | Evaluate the next @n@ elements of a lazy list in the background while the
-- current one is being used. Only a window is held, not the whole list.
evaluateAhead :: Int -> [a] -> [a]
evaluateAhead n xs = go xs (foldr spark (drop n xs) (take n xs))
  where
    go (y : ys) (next : later) = next `par` (y : go ys later)
    go ys       []             = ys
    go []       _              = []
    spark y rest = y `par` rest

chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs = case splitAt n xs of
  ([], _)       -> []
  (chunk, rest) -> chunk : chunksOf n rest

-- Questions to a finished summary --------------------------------------------

-- | The @n@ largest groups by the given measure, leaving out zeros.
topBy :: (v -> Int) -> Int -> Counts k v -> [(k, v)]
topBy measure n = take n . sortOn (Down . measure . snd) . filter ((> 0) . measure . snd)
                . Map.toList . getCounts

-- | Traffic by hour of the day, UTC, from the first busy hour to the last. Quiet
-- hours in between are included, because a gap can be a symptom.
perHour :: Summary -> [(Int, Traffic)]
perHour s = [(h, Map.findWithDefault mempty h busy) | h <- hours]
  where
    busy  = Map.mapKeysWith (<>) (\(Minute m) -> (m `div` 60) `mod` 24) (getCounts (sMinutes s))
    hours = case (Map.lookupMin busy, Map.lookupMax busy) of
      (Just (from, _), Just (to, _)) -> [from .. to]
      _                              -> []
