-- | Grammars of the supported log formats, written with "LogFold.Parser".
module LogFold.Format
  ( Line (..)
  , parseLine
  , parseEntry
  ) where

import Control.Applicative (many, optional, (<|>))
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, DiffTime, UTCTime (..), addUTCTime, fromGregorianValid, secondsToDiffTime)

import LogFold.Parser
import LogFold.Types

-- | The result of reading one line. A bad line is a value, not an exception,
-- so one broken line never stops the analysis.
data Line
  = Parsed Entry
  | Malformed !Int Text Failure
  deriving (Eq, Show)

parseLine :: Int -> Text -> Line
parseLine number text = either (Malformed number text) Parsed (parseEntry text)

parseEntry :: Text -> Either Failure Entry
parseEntry = parseAll entry . T.stripEnd

entry :: Parser Entry
entry = App <$> appEntry <|> Access <$> accessEntry

-- Application log:  2026-12-20 14:03:11 ERROR [payments] Card declined -------

appEntry :: Parser AppEntry
appEntry = do
  time      <- isoTime
  spaces
  severity  <- lexeme level
  component <- lexeme (between (char '[') (char ']') (takeWhile1 (/= ']')))
  AppEntry time severity component <$> takeWhile0 (const True)

isoTime :: Parser UTCTime
isoTime = UTCTime <$> isoDay <* (char 'T' <|> char ' ') <*> clock
                  <* optional fraction <* optional (char 'Z')
  where fraction = (char '.' <|> char ',') *> decimal

isoDay :: Parser Day
isoDay = validDay isoDate

isoDate :: Parser (Int, Int, Int)
isoDate = (,,) <$> digits 4 <* char '-' <*> digits 2 <* char '-' <*> digits 2 <?> "a date"

level :: Parser Level
level = choice (alias : map named [minBound .. maxBound]) <?> "a log level"
  where
    alias   = WARN <$ string "WARNING"
    named l = l <$ string (levelName l)

-- Access log (Common and Combined Log Format, used by Apache and nginx) ------
--   203.0.113.7 - - [20/Dec/2026:14:03:11 +0200] "GET /a HTTP/1.1" 200 512

-- | A line that starts with a date is never an access-log line. Saying so here
-- keeps the error message about the date or level, where the problem is.
accessEntry :: Parser AccessEntry
accessEntry = do
  notFollowedBy "a host name" isoDate
  host           <- word <?> "a host name"
  _ident         <- word <?> "an identity or '-'"
  _user          <- word <?> "a user or '-'"
  time           <- lexeme (between (char '[') (char ']') clfTime)
  (method, path) <- request <$> lexeme quoted
  status         <- lexeme (check "an HTTP status" (\s -> s >= 100 && s < 600) (digits 3))
  size           <- lexeme (0 <$ char '-' <|> decimal)
  _refererAgent  <- many (lexeme quoted)
  pure (AccessEntry host time method path status size)
  where word = lexeme (takeWhile1 (not . isSpace))

-- | Text in double quotes; a backslash protects the character after it.
quoted :: Parser Text
quoted = between (char '"') (char '"') (T.concat <$> many (plain <|> escaped))
  where
    plain   = takeWhile1 (\c -> c /= '"' && c /= '\\')
    escaped = T.cons <$> char '\\' <*> (T.singleton <$> satisfy (const True))

-- | Servers also log requests that are not valid HTTP (port scans, TLS sent to
-- a plain port). They are kept, as method 'Other', and not rejected.
request :: Text -> (Method, Text)
request text = case T.words text of
  [method, path, _version] -> (toMethod method, path)
  _                        -> (Other, "(invalid request)")
  where toMethod m = fromMaybe Other (lookup m [(methodName x, x) | x <- [minBound .. maxBound]])

clfTime :: Parser UTCTime
clfTime = do
  day    <- validDay (flipDate <$> digits 2 <* char '/' <*> month <* char '/' <*> digits 4)
  time   <- char ':' *> clock
  offset <- spaces *> zone
  pure (addUTCTime (negate (fromIntegral offset)) (UTCTime day time))
  where flipDate d m y = (y, m, d)

month :: Parser Int
month = choice (zipWith (\n name -> n <$ string name) [1 ..] names) <?> "a month name"
  where names = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

-- | A time-zone offset such as @+0200@, in seconds.
zone :: Parser Int
zone = (\sign h m -> sign * (h * 3600 + m * 60)) <$> sign' <*> digits 2 <*> digits 2
  where sign' = (1 <$ char '+' <|> (-1) <$ char '-') <?> "a time zone"

-- Shared pieces --------------------------------------------------------------

clock :: Parser DiffTime
clock = convert "a valid time" toSeconds parts
  where
    parts = (,,) <$> digits 2 <* char ':' <*> digits 2 <* char ':' <*> digits 2
    toSeconds (h, m, s)
      | h < 24 && m < 60 && s <= 60 = Just (secondsToDiffTime (fromIntegral (h * 3600 + m * 60 + s)))
      | otherwise                   = Nothing

validDay :: Parser (Int, Int, Int) -> Parser Day
validDay = convert "a valid date" (\(y, m, d) -> fromGregorianValid (fromIntegral y) m d)
