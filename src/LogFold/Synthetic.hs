-- | Reproducible synthetic logs with known problems planted in them. The same
-- seed always gives the same log, so tests can check the exact answer.
module LogFold.Synthetic
  ( accessLog
  , appLog
  , attacker
  , burstStart
  , burstMinutes
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, defaultTimeLocale, formatTime, fromGregorian)

-- | An endless list of pseudo-random numbers (a linear congruential generator).
randoms :: Int -> [Int]
randoms = map (`div` 65536) . drop 1 . iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648)

pick :: [a] -> Int -> a
pick xs r = xs !! (r `mod` length xs)

-- | The client that keeps failing to log in.
attacker :: Text
attacker = "203.0.113.66"

-- | The backend is broken for a few minutes from here.
burstStart :: UTCTime
burstStart = addUTCTime (14 * 3600) midnight

burstMinutes :: Int
burstMinutes = 6

midnight :: UTCTime
midnight = UTCTime (fromGregorian 2026 12 20) 0

-- | @accessLog seed n@ is one day of traffic in @n@ lines.
accessLog :: Int -> Int -> [Text]
accessLog seed n = zipWith line [0 .. n - 1] (groupsOf5 (randoms seed))
  where
    line i (a, b, c, d, e)
      | i `mod` 997 == 996 = "-- log rotated --"
      | i `mod` 101 == 100 = render attacker time "POST" "/login" 401 (d `mod` 200)
      | broken             = render host time "POST" "/api/payments" 503 0
      | otherwise          = render host time method path status (d `mod` 20000)
      where
        time   = addUTCTime (fromIntegral (i * 86400 `div` max 1 n)) midnight
        host   = "198.51.100." <> T.pack (show (a `mod` 200 + 1))
        broken = time >= burstStart
              && time < addUTCTime (fromIntegral (burstMinutes * 60)) burstStart
              && b `mod` 10 < 7
        (method, path) = pick (routes c) b
        status         = if e `mod` 400 == 0 then 500 else pick [200, 200, 200, 200, 200, 200, 200, 304, 302, 404] (e `div` 400)

    routes c = [ ("GET", "/"), ("GET", "/products?page=" <> num (c `mod` 40)), ("GET", "/products/" <> num (c `mod` 900))
               , ("GET", "/api/orders/" <> num c), ("POST", "/api/orders"), ("POST", "/login") ]
    num = T.pack . show

    render host time method path status size = T.concat
      [ host, " - - [", T.pack (formatTime defaultTimeLocale "%d/%b/%Y:%H:%M:%S +0000" time), "] \""
      , method, " ", path, " HTTP/1.1\" ", num (status :: Int), " ", num (size :: Int), " \"-\" \"Mozilla/5.0\"" ]

-- | Application log of the same day.
appLog :: Int -> Int -> [Text]
appLog seed n = zipWith line [0 .. n - 1] (groupsOf5 (randoms seed))
  where
    line i (a, b, _, _, _) = T.unwords [stamp i, severity, "[" <> component <> "]", message]
      where
        component           = pick ["auth", "orders", "payments", "mailer"] a
        (severity, message) = pick entries b
    stamp i = T.pack (formatTime defaultTimeLocale "%F %T" (addUTCTime (fromIntegral (i * 86400 `div` max 1 n)) midnight))
    entries = replicate 6 ("INFO", "Request handled") ++ replicate 2 ("DEBUG", "Cache miss")
           ++ [("WARN", "Slow query"), ("ERROR", "Connection reset by peer")]

groupsOf5 :: [a] -> [(a, a, a, a, a)]
groupsOf5 (a : b : c : d : e : rest) = (a, b, c, d, e) : groupsOf5 rest
groupsOf5 _                          = []
