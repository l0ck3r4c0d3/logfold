-- | Writes a synthetic log: logfold-gen (access|app) LINES [SEED]
module Main (main) where

import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

import LogFold.Synthetic (accessLog, appLog)

main :: IO ()
main = do
  args <- getArgs
  case args of
    kind : size : seed | Just make <- lookup kind kinds
                       , Just n <- readMaybe size
                       , Just s <- traverse readMaybe seed
                       , length s <= 1 -> mapM_ TIO.putStrLn (make (headOr 2026 s) n)
    _ -> die "Usage: logfold-gen (access|app) LINES [SEED]"
  where
    kinds          = [("access", accessLog), ("app", appLog)]
    headOr d xs    = case xs of { x : _ -> x; [] -> d }
