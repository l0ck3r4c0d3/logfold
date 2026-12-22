-- | A small parser-combinator library written for this project.
--
-- A parser is a function from input text to either an error or a result
-- together with the input that is left. Everything else in the module is
-- built by combining such functions.
module LogFold.Parser
  ( Parser
  , Failure (..)
  , parseAll
  , describeFailure
    -- * Primitive parsers
  , satisfy
  , char
  , string
  , takeWhile0
  , takeWhile1
  , digits
  , eof
    -- * Combinators
  , (<?>)
  , check
  , convert
  , notFollowedBy
  , decimal
  , spaces
  , lexeme
  , between
  , chainl1
  , choice
  ) where

import Control.Applicative (Alternative (..))
import Data.Char (isDigit, isSpace)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

newtype Parser a = Parser { runParser :: Text -> Either Stuck (a, Text) }

-- | Where a parser got stuck (the unread input) and what it wanted there.
data Stuck = Stuck Text [Text]

instance Functor Parser where
  fmap f (Parser p) = Parser $ \input -> case p input of
    Left err        -> Left err
    Right (a, rest) -> Right (f a, rest)

instance Applicative Parser where
  pure a = Parser $ \input -> Right (a, input)
  Parser pf <*> Parser pa = Parser $ \input -> case pf input of
    Left err        -> Left err
    Right (f, rest) -> case pa rest of
      Left err         -> Left err
      Right (a, rest') -> Right (f a, rest')

instance Monad Parser where
  Parser p >>= next = Parser $ \input -> case p input of
    Left err        -> Left err
    Right (a, rest) -> runParser (next a) rest

-- | '<|>' tries the second parser on the same input when the first one fails.
-- If both fail, the error of the one that read further is reported.
instance Alternative Parser where
  empty = Parser $ \input -> Left (Stuck input [])
  Parser p <|> Parser q = Parser $ \input -> case p input of
    Right ok  -> Right ok
    Left errP -> case q input of
      Right ok  -> Right ok
      Left errQ -> Left (furthest errP errQ)

furthest :: Stuck -> Stuck -> Stuck
furthest a@(Stuck restA wantA) b@(Stuck restB wantB) =
  case compare (T.length restA) (T.length restB) of
    LT -> a
    GT -> b
    EQ -> Stuck restA (nub (wantA ++ wantB))

-- | An error as the user sees it: a column (from 1) and what was expected.
data Failure = Failure
  { failColumn   :: !Int
  , failExpected :: [Text]
  } deriving (Eq, Show)

-- | Run a parser that has to consume the whole input.
parseAll :: Parser a -> Text -> Either Failure a
parseAll p input = case runParser (p <* eof) input of
  Right (a, _)            -> Right a
  Left (Stuck rest wants) -> Left (Failure (T.length input - T.length rest + 1) wants)

describeFailure :: Failure -> Text
describeFailure (Failure column wants) =
  "column " <> T.pack (show column) <> ": expected " <> alternatives
  where
    alternatives
      | null wants = "something else"
      | otherwise  = T.intercalate " or " wants

-- Primitive parsers ---------------------------------------------------------

satisfy :: (Char -> Bool) -> Parser Char
satisfy ok = Parser $ \input -> case T.uncons input of
  Just (c, rest) | ok c -> Right (c, rest)
  _                     -> Left (Stuck input ["another character"])

char :: Char -> Parser Char
char c = satisfy (== c) <?> T.pack (show c)

string :: Text -> Parser Text
string s = Parser $ \input -> case T.stripPrefix s input of
  Just rest -> Right (s, rest)
  Nothing   -> Left (Stuck input ["\"" <> s <> "\""])

takeWhile0 :: (Char -> Bool) -> Parser Text
takeWhile0 ok = Parser $ \input -> Right (T.span ok input)

takeWhile1 :: (Char -> Bool) -> Parser Text
takeWhile1 ok = check "some text" (not . T.null) (takeWhile0 ok)

-- | Exactly @n@ digits, as a number.
digits :: Int -> Parser Int
digits n = Parser $ \input ->
  let (ds, rest) = T.splitAt n input
  in if T.length ds == n && T.all isDigit ds
       then Right (toNumber ds, rest)
       else Left (Stuck input [T.pack (show n) <> " digits"])

eof :: Parser ()
eof = Parser $ \input ->
  if T.null input then Right ((), input) else Left (Stuck input ["end of line"])

-- Combinators ---------------------------------------------------------------

infix 0 <?>

-- | Name a parser, so that errors mention the name and not its first character.
(<?>) :: Parser a -> Text -> Parser a
Parser p <?> name = Parser $ \input -> case p input of
  Left (Stuck rest _) | T.length rest == T.length input -> Left (Stuck rest [name])
  other                                                 -> other

-- | Accept a result only if it passes a test.
check :: Text -> (a -> Bool) -> Parser a -> Parser a
check name ok = convert name (\a -> if ok a then Just a else Nothing)

-- | Transform a result with a function that may refuse it.
convert :: Text -> (a -> Maybe b) -> Parser a -> Parser b
convert name f (Parser p) = Parser $ \input -> case p input of
  Left err        -> Left err
  Right (a, rest) -> case f a of
    Nothing -> Left (Stuck input [name])
    Just b  -> Right (b, rest)

-- | Succeeds, without reading anything, only where the given parser fails.
notFollowedBy :: Text -> Parser a -> Parser ()
notFollowedBy name (Parser p) = Parser $ \input -> case p input of
  Right _ -> Left (Stuck input [name])
  Left _  -> Right ((), input)

decimal :: Parser Int
decimal = toNumber <$> check "a number" shortEnough (takeWhile1 isDigit) <?> "a number"
  where shortEnough ds = T.length ds <= 18  -- always fits in an Int

toNumber :: Text -> Int
toNumber = T.foldl' (\acc d -> acc * 10 + fromEnum d - fromEnum '0') 0

spaces :: Parser ()
spaces = () <$ takeWhile0 isSpace

-- | Run a parser and skip the spaces after it.
lexeme :: Parser a -> Parser a
lexeme p = p <* spaces

between :: Parser open -> Parser close -> Parser a -> Parser a
between open close p = open *> p <* close

-- | One or more @p@ joined by a left-associative operator. After an operator
-- another @p@ must follow; 'followedBy' makes sure that the error is reported
-- there, and not at the operator.
chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = p >>= rest
  where rest acc = followedBy op (\f -> p >>= rest . f acc) (pure acc)

-- | If the first parser succeeds, go on with the second and never come back;
-- otherwise run the third one instead.
followedBy :: Parser a -> (a -> Parser b) -> Parser b -> Parser b
followedBy (Parser p) next (Parser otherwise') = Parser $ \input -> case p input of
  Right (a, rest) -> runParser (next a) rest
  Left _          -> otherwise' input

choice :: [Parser a] -> Parser a
choice = foldr (<|>) empty
