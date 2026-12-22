module Main (main) where

import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, defaultTimeLocale, formatTime, fromGregorian, secondsToDiffTime)
import Test.Hspec
import Test.QuickCheck hiding (Failure)

import LogFold.Format
import LogFold.Options
import LogFold.Parser
import LogFold.Query
import LogFold.Render
import LogFold.Rules
import LogFold.Stats
import LogFold.Synthetic
import LogFold.Types

main :: IO ()
main = hspec $ do
  describe "Parser" parserSpec
  describe "Format" formatSpec
  describe "Query" querySpec
  describe "Stats" statsSpec
  describe "Rules" rulesSpec
  describe "Render" renderSpec
  describe "Options" optionsSpec

-- Examples and properties, module by module -----------------------------------

parserSpec :: Spec
parserSpec = do
  it "reports the column and what was expected" $
    parseAll (string "ab" *> char ':' *> decimal) "ab:x" `shouldBe` Left (Failure 4 ["a number"])
  it "reports the alternative that read further" $
    parseAll (choice [string "a" *> string "b", string "x"]) "ac" `shouldBe` Left (Failure 2 ["\"b\""])
  it "groups a chain of operators to the left" $
    parseAll (decimal `chainl1` ((-) <$ char '-')) "10-3-2" `shouldBe` Right 5
  it "refuses numbers that do not fit in an Int" $
    parseAll decimal (T.replicate 30 "9") `shouldSatisfy` isLeft

formatSpec :: Spec
formatSpec = do
  it "reads a Combined Log Format line and converts the time to UTC" $
    parseEntry "203.0.113.7 - bob [20/Dec/2026:14:03:11 +0200] \"GET /a?b=1 HTTP/1.1\" 200 512 \"-\" \"curl/8.0\""
      `shouldBe` Right (Access (AccessEntry "203.0.113.7" (utc 20 12 3 11) GET "/a?b=1" 200 512))
  it "reads an application log line" $
    parseEntry "2026-12-20T14:03:11.250Z WARNING [db pool] Slow query"
      `shouldBe` Right (App (AppEntry (utc 20 14 3 11) WARN "db pool" "Slow query"))
  it "keeps requests that are not valid HTTP" $
    fmap isInvalid (parseEntry "1.1.1.1 - - [20/Dec/2026:14:03:11 +0000] \"\\x16\\x03\" 400 -") `shouldBe` Right True
  it "copes with an escaped quote in the user agent" $
    parseEntry "1.1.1.1 - - [20/Dec/2026:14:03:11 +0000] \"GET / HTTP/1.1\" 200 1 \"-\" \"a \\\" b\"" `shouldSatisfy` (not . isLeft)
  it "rejects a date that does not exist" $
    parseEntry "2026-02-30 10:00:00 INFO [a] b" `shouldBe` Left (Failure 1 ["a valid date", "a host name"])
  it "rejects an unknown level and shows where it is" $
    parseEntry "2026-12-20 14:03:11 EROR [a] b" `shouldBe` Left (Failure 21 ["a log level"])
  it "reads back every entry that is written out" $ property $ \(AnyEntry e) ->
    parseEntry (writeEntry e) === Right e
  it "gives an answer for any text at all" $ property $ \s ->
    parseEntry (T.pack s) `seq` True
  where isInvalid e = case e of { Access a -> aMethod a == Other; App _ -> False }

querySpec :: Spec
querySpec = do
  it "gives 'and' priority over 'or'" $
    parseQuery "status = 1 or status = 2 and status = 3"
      `shouldBe` Right (NumIs Status Eq 1 `Or` (NumIs Status Eq 2 `And` NumIs Status Eq 3))
  it "refuses a text operator on a number field" $
    parseQuery "status contains 5" `shouldSatisfy` isLeft
  it "points at a misspelled operator" $
    either failColumn (const 0) (parseQuery "status >= 500 and path contians x") `shouldBe` 24
  it "orders levels by severity" $
    map (\l -> matches "level >= WARN" (App (AppEntry (utc 20 0 0 0) l "a" "b"))) [DEBUG ..]
      `shouldBe` [False, False, True, True, True]
  it "is false for a field that the entry does not have" $
    matches "status >= 0" (App (AppEntry (utc 20 0 0 0) INFO "a" "b")) `shouldBe` False
  it "reads back every query that is printed" $ property $ \(AnyQuery q) ->
    parseQuery (showQuery q) === Right q
  it "obeys De Morgan's law" $ property $ \(AnyQuery a) (AnyQuery b) (AnyEntry e) ->
    compileQuery (Not (And a b)) e === compileQuery (Or (Not a) (Not b)) e
  where matches text = either (const (const False)) compileQuery (parseQuery text)

statsSpec :: Spec
statsSpec = do
  it "has an associative <>" $ property $ \(AnyLog x) (AnyLog y) (AnyLog z) ->
    let (a, b, c) = (summary x, summary y, summary z) in (a <> b) <> c === a <> (b <> c)
  it "has mempty as identity" $ property $ \(AnyLog x) ->
    (summary x <> mempty, mempty <> summary x) === (summary x, summary x)
  it "gives the same result when the log is cut in two" $ property $ \(AnyLog x) (NonNegative n) ->
    let (front, back) = splitAt n x in summary front <> summary back === summary x
  it "gives the same result in parallel" $ withMaxSuccess 30 $ forAll (choose (0, 9000)) $ \n ->
    let ls = zip [1 ..] (accessLog n n) in analyseParallel (const True) ls === analyse (const True) ls
  it "accounts for every line" $ property $ \(AnyLog x) (AnyQuery q) ->
    let s = analyse (compileQuery q) x in tHits (sTotal s) + sSkipped s + sMalformed s === length x
  it "normalises a path only once" $ property $ \(AnyEntry e) -> case e of
    Access a -> normalisePath (normalisePath (aPath a)) === normalisePath (aPath a)
    App _    -> property True
  it "groups identifiers into one route" $
    map normalisePath ["/orders/17?x=1", "/orders/42", "/v1/f/123e4567-e89b-12d3-a456-426614174000"]
      `shouldBe` ["/orders/:id", "/orders/:id", "/v1/f/:id"]
  where summary = analyse (const True)

rulesSpec :: Spec
rulesSpec = do
  it "finds exactly the problems planted in a synthetic log" $ do
    let s = analyse (const True) (zip [1 ..] (accessLog 7 60000))
    map (\(Incident a b _) -> (a, b)) (incidents defaultThresholds s)
      `shouldBe` [(burstStart, addUTCTime (fromIntegral (burstMinutes * 60)) burstStart)]
    map alertTitle (evaluate defaultThresholds s) `shouldBe` ["Failure burst", "Possible password guessing"]
    concatMap (T.words . alertDetail) (evaluate defaultThresholds s) `shouldSatisfy` elem (attacker <> ":")
  it "joins neighbouring minutes and keeps separate periods apart" $
    incidents defaultThresholds (failuresAt [10, 11, 12, 20])
      `shouldBe` [Incident (at 10) (at 13) 60, Incident (at 20) (at 21) 20]
  it "stays silent on an empty log" $
    evaluate defaultThresholds mempty `shouldBe` []
  where
    at m = minuteStart (Minute m)
    failuresAt ms = mempty { sMinutes = Counts (Map.fromList [(Minute m, Traffic 20 20 0) | m <- ms]) }

renderSpec :: Spec
renderSpec = do
  it "escapes JSON strings" $
    encode (JObject [("a\"b", JString "line\nend\\")]) `shouldBe` "{\"a\\\"b\":\"line\\u000aend\\\\\"}"
  it "renders an empty summary" $
    take 1 (T.lines (renderText 5 [] mempty)) `shouldBe` ["Entries      0"]
  it "shows every part of a small log in the text report" $
    map T.stripStart (T.lines (renderText 5 [Alert Notice "Title" "detail"] small)) `shouldSatisfy` \found -> all (`elem` found)
      [ "Failures     2 (66.67%)", "Unreadable   1", "Period       2026-12-20 10:00:00 .. 2026-12-20 12:00:00 UTC"
      , "[NOTICE] Title: detail"
      , "GET /a/:id" <> T.replicate 40 " " <> "2" <> T.replicate 8 " " <> "1 failed"
      , "11 " <> T.replicate 48 " " <> "0" <> T.replicate 8 " " <> "0 failed"
      , "line 4, column 1: expected a date or a host name" ]
  it "puts the same numbers into JSON" $
    renderJson 5 [] small `shouldSatisfy` \json -> all (`T.isInfixOf` json)
      [ "{\"total\":{\"entries\":3,\"failures\":2,\"bytes\":30}", "\"unreadable\":1"
      , "{\"from\":\"2026-12-20T10:00:00Z\",\"to\":\"2026-12-20T12:00:00Z\"}"
      , "{\"route\":\"GET /a/:id\",\"entries\":2,\"failures\":1,\"bytes\":30}"
      , "{\"level\":\"ERROR\",\"entries\":1,\"failures\":1,\"bytes\":0}" ]
  where
    small = analyse (const True) (zip [1 ..]
      [ "h - - [20/Dec/2026:10:00:00 +0000] \"GET /a/1 HTTP/1.1\" 200 10"
      , "h - - [20/Dec/2026:10:30:00 +0000] \"GET /a/2 HTTP/1.1\" 500 20"
      , "2026-12-20 12:00:00 ERROR [db] Down"
      , "" ])

optionsSpec :: Spec
optionsSpec = do
  it "accepts files and flags in any order" $
    parseArgs ["a.log", "--top", "3", "b.log", "--json"]
      `shouldBe` Right (Run defaults { optFiles = ["a.log", "b.log"], optTop = 3, optFormat = AsJson })
  it "explains what is wrong" $
    map parseArgs [["--top", "0"], ["--where"], ["--nope"]]
      `shouldBe` [Left "--top needs a positive number", Left "--where needs a value", Left "unknown option --nope"]

-- Random test data ------------------------------------------------------------

newtype AnyEntry = AnyEntry Entry deriving Show
newtype AnyQuery = AnyQuery Query deriving Show
newtype AnyLog   = AnyLog [(Int, Text)] deriving Show

instance Arbitrary AnyEntry where
  arbitrary = AnyEntry <$> oneof
    [ Access <$> (AccessEntry <$> name <*> time <*> elements (filter (/= Other) [minBound ..]) <*> path
                              <*> choose (100, 599) <*> choose (0, 1000000))
    , App <$> (AppEntry <$> time <*> arbitraryBoundedEnum <*> name <*> message)
    ]
    where
      time    = addUTCTime . fromIntegral <$> choose (0, 5 * 86400 :: Int) <*> pure (utc 18 0 0 0)
      path    = T.concat <$> listOf1 (T.cons '/' <$> oneof [name, T.pack . show <$> choose (0, 99999 :: Int)])
      message = T.unwords <$> listOf1 name

instance Arbitrary AnyQuery where
  arbitrary = AnyQuery <$> sized query
    where
      query n | n <= 1    = oneof [ NumIs <$> anyOne <*> anyOne <*> choose (0, 1000)
                                  , TextIs <$> anyOne <*> anyOne <*> (T.pack <$> listOf (elements "ab /\"\\?="))
                                  , LevelIs <$> anyOne <*> anyOne ]
              | otherwise = oneof [ And <$> half <*> half, Or <$> half <*> half, Not <$> query (n - 1), query 1 ]
        where half = query (n `div` 2)
      anyOne :: (Bounded a, Enum a) => Gen a
      anyOne = arbitraryBoundedEnum
  shrink (AnyQuery q) = map AnyQuery (case q of
    And a b -> [a, b]
    Or a b  -> [a, b]
    Not a   -> [a]
    _       -> [])

instance Arbitrary AnyLog where
  arbitrary = AnyLog . zip [1 ..] <$> listOf (frequency [(9, good), (1, pure "??? broken")])
    where good = (\(AnyEntry e) -> writeEntry e) <$> arbitrary
  shrink (AnyLog ls) = map AnyLog (shrinkList (const []) ls)

name :: Gen Text
name = T.pack <$> listOf1 (elements (['a' .. 'z'] ++ ['0' .. '9'] ++ ".-"))

utc :: Int -> Int -> Int -> Int -> UTCTime
utc d h m s = UTCTime (fromGregorian 2026 12 d) (secondsToDiffTime (fromIntegral (h * 3600 + m * 60 + s)))

-- | The inverse of 'parseEntry', needed only by the tests.
writeEntry :: Entry -> Text
writeEntry (Access a) = T.concat
  [ aHost a, " - - [", stamp "%d/%b/%Y:%H:%M:%S +0000" (aTime a), "] \"", methodName (aMethod a), " ", aPath a
  , " HTTP/1.1\" ", T.pack (show (aStatus a)), " ", T.pack (show (aBytes a)) ]
writeEntry (App p) = T.concat
  [ stamp "%F %T" (pTime p), " ", levelName (pLevel p), " [", pComponent p, "] ", pMessage p ]

stamp :: String -> UTCTime -> Text
stamp f = T.pack . formatTime defaultTimeLocale f
