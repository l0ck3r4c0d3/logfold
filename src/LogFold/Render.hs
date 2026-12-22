-- | Turning a 'Summary' into text for people or JSON for programs.
module LogFold.Render
  ( renderText
  , renderJson
  , Json (..)
  , encode
  ) where

import Data.Char (isControl, ord)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Numeric (showFFloat, showHex)

import LogFold.Parser (describeFailure)
import LogFold.Rules
import LogFold.Stats
import LogFold.Types

-- Plain text -----------------------------------------------------------------

renderText :: Int -> [Alert] -> Summary -> Text
renderText top alerts s = T.unlines (concat (filter (not . null)
  [ overview s
  , section "ALERTS" (map alertLine alerts)
  , section "STATUS CODES" (trafficRows (T.pack . show) (Map.toList (getCounts (sStatuses s))))
  , section "LEVELS" (trafficRows levelName (Map.toList (getCounts (sLevels s))))
  , section "TOP ROUTES" (trafficRows routeName (topBy tHits top (sRoutes s)))
  , section "ROUTES WITH MOST FAILURES" (trafficRows routeName (topBy tFailures top (sRoutes s)))
  , section "TOP COMPONENTS" (trafficRows id (topBy tHits top (sComponents s)))
  , section "TOP CLIENTS" [padRight 42 h <> padLeft 9 (number (hHits t)) | (h, t) <- topBy hHits top (sHosts s)]
  , section "ENTRIES PER HOUR (UTC)" (histogram (perHour s))
  , section "FIRST UNREADABLE LINES" [ "line " <> number n <> ", " <> describeFailure f | (n, f) <- sSamples s ]
  ]))

overview :: Summary -> [Text]
overview s =
  [ "Entries      " <> number (tHits total)
  , "Failures     " <> number (tFailures total) <> " (" <> percent (tFailures total) (tHits total) <> ")"
  , "Sent         " <> number (tBytes total) <> " bytes"
  , "Filtered out " <> number (sSkipped s)
  , "Unreadable   " <> number (sMalformed s)
  , "Period       " <> period (sSpan s)
  ]
  where
    total = sTotal s
    period NoSpan      = "none"
    period (Span a b) = timestamp a <> " .. " <> timestamp b <> " UTC"

section :: Text -> [Text] -> [Text]
section _ []       = []
section title rows = "" : title : map ("  " <>) rows

alertLine :: Alert -> Text
alertLine a = "[" <> T.toUpper (T.pack (show (alertSeverity a))) <> "] " <> alertTitle a <> ": " <> alertDetail a

trafficRows :: (k -> Text) -> [(k, Traffic)] -> [Text]
trafficRows name rows =
  [ padRight 42 (name k) <> padLeft 9 (number (tHits t)) <> padLeft 9 (number (tFailures t)) <> " failed"
  | (k, t) <- rows
  ]

histogram :: [(Int, Traffic)] -> [Text]
histogram rows =
  [ T.justifyRight 2 '0' (number h) <> " " <> padRight 40 (T.replicate (scaled (tHits t)) "#")
      <> padLeft 9 (number (tHits t)) <> padLeft 9 (number (tFailures t)) <> " failed"
  | (h, t) <- rows
  ]
  where
    largest  = maximum (1 : map (tHits . snd) rows)
    scaled n = (n * 40 + largest - 1) `div` largest

routeName :: (Method, Text) -> Text
routeName (Other, path) = path
routeName (m, path)     = methodName m <> " " <> path

number :: Int -> Text
number = T.pack . show

percent :: Int -> Int -> Text
percent _ 0 = "0%"
percent a b = T.pack (showFFloat (Just 2) (100 * fromIntegral a / fromIntegral b :: Double) "%")

padLeft, padRight :: Int -> Text -> Text
padLeft n  = T.justifyRight n ' '
padRight n = T.justifyLeft n ' '

timestamp :: UTCTime -> Text
timestamp = T.pack . formatTime defaultTimeLocale "%F %T"

-- JSON -----------------------------------------------------------------------

data Json
  = JNull
  | JNumber Int
  | JString Text
  | JArray [Json]
  | JObject [(Text, Json)]
  deriving (Eq, Show)

encode :: Json -> Text
encode json = case json of
  JNull      -> "null"
  JNumber n  -> number n
  JString t  -> "\"" <> T.concatMap escape t <> "\""
  JArray xs  -> "[" <> T.intercalate "," (map encode xs) <> "]"
  JObject kv -> "{" <> T.intercalate "," [encode (JString k) <> ":" <> encode v | (k, v) <- kv] <> "}"
  where
    escape '"'  = "\\\""
    escape '\\' = "\\\\"
    escape c
      | isControl c = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
      | otherwise   = T.singleton c

renderJson :: Int -> [Alert] -> Summary -> Text
renderJson top alerts s = encode (JObject
  [ ("total", trafficJson [] (sTotal s))
  , ("filteredOut", JNumber (sSkipped s))
  , ("unreadable", JNumber (sMalformed s))
  , ("period", periodJson (sSpan s))
  , ("alerts", JArray (map alertJson alerts))
  , ("statuses", JArray [trafficJson [("status", JNumber k)] t | (k, t) <- Map.toList (getCounts (sStatuses s))])
  , ("levels", JArray [trafficJson [("level", JString (levelName k))] t | (k, t) <- Map.toList (getCounts (sLevels s))])
  , ("routes", JArray [trafficJson [("route", JString (routeName k))] t | (k, t) <- topBy tHits top (sRoutes s)])
  , ("components", JArray [trafficJson [("component", JString k)] t | (k, t) <- topBy tHits top (sComponents s)])
  , ("hours", JArray [trafficJson [("hour", JNumber k)] t | (k, t) <- perHour s])
  ]) <> "\n"
  where
    periodJson NoSpan     = JNull
    periodJson (Span a b) = JObject [("from", JString (iso a)), ("to", JString (iso b))]
    iso = T.pack . formatTime defaultTimeLocale "%FT%TZ"

trafficJson :: [(Text, Json)] -> Traffic -> Json
trafficJson key t = JObject (key ++
  [("entries", JNumber (tHits t)), ("failures", JNumber (tFailures t)), ("bytes", JNumber (tBytes t))])

alertJson :: Alert -> Json
alertJson a = JObject
  [ ("severity", JString (T.toLower (T.pack (show (alertSeverity a)))))
  , ("title", JString (alertTitle a))
  , ("detail", JString (alertDetail a))
  ]
