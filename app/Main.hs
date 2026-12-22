-- | The only module that performs input and output.
module Main (main) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stderr, stdout, utf8)

import LogFold.Options
import LogFold.Query (compileQuery)
import LogFold.Render (renderJson, renderText)
import LogFold.Rules (defaultThresholds, evaluate)
import LogFold.Stats (Summary, analyse, analyseParallel)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  case parseArgs args of
    Left problem    -> TIO.hPutStrLn stderr ("logfold: " <> problem <> "\nTry: logfold --help") >> exitFailure
    Right ShowHelp  -> TIO.putStr usage
    Right (Run opt) -> do
      summaries <- mapM (summariseFile opt) (sources opt)
      TIO.putStr (report opt (mconcat summaries))

sources :: Options -> [IO BL.ByteString]
sources opt = case optFiles opt of
  []    -> [BL.getContents]
  files -> map BL.readFile files

-- | Files are read lazily, piece by piece, while the fold consumes them.
summariseFile :: Options -> IO BL.ByteString -> IO Summary
summariseFile opt source = do
  contents <- source
  pure $! run (maybe (const True) compileQuery (optQuery opt)) (numberedLines contents)
  where run = if optParallel opt then analyseParallel else analyse

numberedLines :: BL.ByteString -> [(Int, Text)]
numberedLines contents =
  [ (n, text)
  | (n, raw) <- zip [1 ..] (BLC.lines contents)
  , let text = decodeUtf8With lenientDecode (BL.toStrict raw)
  , not (T.null (T.strip text))
  ]

report :: Options -> Summary -> Text
report opt s = render (optTop opt) (evaluate defaultThresholds s) s
  where render = case optFormat opt of
          AsText -> renderText
          AsJson -> renderJson
