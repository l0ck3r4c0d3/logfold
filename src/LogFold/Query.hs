-- | The filter language used by @--where@, for example
--
-- > status >= 500 and (path contains "/api" or method = POST)
--
-- A query goes through two pure steps: text is parsed into a 'Query' tree, and
-- the tree is compiled into an ordinary function @Entry -> Bool@.
module LogFold.Query
  ( Query (..)
  , NumField (..)
  , TextField (..)
  , Cmp (..)
  , TextOp (..)
  , parseQuery
  , compileQuery
  , showQuery
  ) where

import Control.Applicative (many, (<|>))
import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..))

import LogFold.Parser
import LogFold.Types

-- | Number fields can only be compared with numbers and text fields with text.
-- A query such as @status contains "x"@ has no representation in this type.
data Query
  = NumIs NumField Cmp Int
  | TextIs TextField TextOp Text
  | LevelIs Cmp Level
  | And Query Query
  | Or Query Query
  | Not Query
  deriving (Eq, Show)

data NumField = Status | Bytes | Hour
  deriving (Eq, Show, Enum, Bounded)

data TextField = Host | Path | MethodName | Component | Message
  deriving (Eq, Show, Enum, Bounded)

data Cmp = Eq | Ne | Lt | Le | Gt | Ge
  deriving (Eq, Show, Enum, Bounded)

data TextOp = Is | IsNot | Contains | StartsWith
  deriving (Eq, Show, Enum, Bounded)

-- From tree to function ------------------------------------------------------

-- | A comparison with a field that an entry does not have is false: an
-- application log line has no status, so @status >= 500@ rejects it.
compileQuery :: Query -> Entry -> Bool
compileQuery q = case q of
  NumIs field op n   -> maybe False (\x -> compareWith op x n) . numField field
  TextIs field op t  -> maybe False (\x -> textWith op x t) . textField field
  LevelIs op l       -> maybe False (\x -> compareWith op x l) . entryLevel
  And a b            -> both (&&) a b
  Or a b             -> both (||) a b
  Not a              -> not . compileQuery a
  where
    both combine a b =
      let (f, g) = (compileQuery a, compileQuery b)
      in \e -> f e `combine` g e

compareWith :: Ord a => Cmp -> a -> a -> Bool
compareWith op = case op of
  Eq -> (==)
  Ne -> (/=)
  Lt -> (<)
  Le -> (<=)
  Gt -> (>)
  Ge -> (>=)

textWith :: TextOp -> Text -> Text -> Bool
textWith op actual t = case op of
  Is         -> actual == t
  IsNot      -> actual /= t
  Contains   -> t `T.isInfixOf` actual
  StartsWith -> t `T.isPrefixOf` actual

numField :: NumField -> Entry -> Maybe Int
numField Hour e            = Just (hourOf (entryTime e))
numField Status (Access a) = Just (aStatus a)
numField Bytes (Access a)  = Just (aBytes a)
numField _ (App _)         = Nothing

hourOf :: UTCTime -> Int
hourOf t = floor (utctDayTime t) `div` 3600

textField :: TextField -> Entry -> Maybe Text
textField Host (Access a)       = Just (aHost a)
textField Path (Access a)       = Just (aPath a)
textField MethodName (Access a) = Just (methodName (aMethod a))
textField Component (App p)     = Just (pComponent p)
textField Message (App p)       = Just (pMessage p)
textField _ _                   = Nothing

entryLevel :: Entry -> Maybe Level
entryLevel (App p)    = Just (pLevel p)
entryLevel (Access _) = Nothing

-- From text to tree ----------------------------------------------------------

parseQuery :: Text -> Either Failure Query
parseQuery = parseAll (spaces *> query)

-- | One function per level of precedence: @or@ binds weakest, then @and@,
-- then @not@.
query, conjunction, term, comparison :: Parser Query
query       = conjunction `chainl1` (Or <$ keyword "or")
conjunction = term `chainl1` (And <$ keyword "and")
term        = Not <$> (keyword "not" *> term)
          <|> between (symbol "(") (symbol ")") query
          <|> comparison
comparison  = NumIs <$> oneOf numFieldName <*> oneOf cmpName <*> lexeme decimal
          <|> TextIs <$> oneOf textFieldName <*> oneOf textOpName <*> value
          <|> LevelIs <$> (keyword "level" *> oneOf cmpName) <*> oneOf levelName

-- | Parse any value of an enumeration by the name it is printed with. Longer
-- names go first, so that @<=@ is not read as @<@.
oneOf :: (Enum a, Bounded a) => (a -> Text) -> Parser a
oneOf name = choice [x <$ word (name x) | n <- [longest, longest - 1 .. 1], x <- universe, T.length (name x) == n]
  where
    universe = [minBound .. maxBound]
    longest  = maximum (map (T.length . name) universe)
    word w | T.all isAlphaNum w = keyword w
           | otherwise          = symbol w

symbol :: Text -> Parser Text
symbol = lexeme . string

-- | A whole word: @or@ must not match the beginning of @order@.
keyword :: Text -> Parser Text
keyword w = lexeme (string w <* notFollowedBy ("\"" <> w <> "\"") (satisfy isAlphaNum))

-- | A bare word, or text in quotes when it has spaces or symbols in it.
value :: Parser Text
value = lexeme (quotedText <|> bare) <?> "a value"
  where
    bare       = takeWhile1 isBare
    quotedText = between (char '"') (char '"') (T.concat <$> many piece)
    piece      = takeWhile1 (\c -> c /= '"' && c /= '\\')
             <|> char '\\' *> (T.singleton <$> satisfy (`elem` ['"', '\\']))

isBare :: Char -> Bool
isBare c = isAlphaNum c || c `elem` ("/._-:" :: String)

-- From tree back to text -----------------------------------------------------

showQuery :: Query -> Text
showQuery q = case q of
  NumIs f op n  -> T.unwords [numFieldName f, cmpName op, T.pack (show n)]
  TextIs f op t -> T.unwords [textFieldName f, textOpName op, quote t]
  LevelIs op l  -> T.unwords ["level", cmpName op, levelName l]
  And a b       -> parens (showQuery a <> " and " <> showQuery b)
  Or a b        -> parens (showQuery a <> " or " <> showQuery b)
  Not a         -> "not " <> showQuery a
  where
    parens t = "(" <> t <> ")"
    quote t  = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t) <> "\""

numFieldName :: NumField -> Text
numFieldName f = case f of
  Status -> "status"
  Bytes  -> "bytes"
  Hour   -> "hour"

textFieldName :: TextField -> Text
textFieldName f = case f of
  Host       -> "host"
  Path       -> "path"
  MethodName -> "method"
  Component  -> "component"
  Message    -> "message"

cmpName :: Cmp -> Text
cmpName op = case op of
  Eq -> "="
  Ne -> "!="
  Lt -> "<"
  Le -> "<="
  Gt -> ">"
  Ge -> ">="

textOpName :: TextOp -> Text
textOpName op = case op of
  Is         -> "="
  IsNot      -> "!="
  Contains   -> "contains"
  StartsWith -> "startswith"
