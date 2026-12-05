module Ask.Cli
  ( cliBanner
  , runCli
  , module Ask.Cli.Command
  , module Ask.Cli.Naming
  , module Ask.Cli.Templates
  , module Ask.Cli.Generator
  ) where

import Ask.Cli.Command
import Ask.Cli.Generator
import Ask.Cli.Naming
import Ask.Cli.Templates
import Ask.Core (askVersion)
import Control.Exception (catch)
import Data.Text qualified as T
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

cliBanner :: String
cliBanner = "Ask CLI v" ++ askVersion

runCli :: [String] -> IO ()
runCli args = case parseArgs args of
  Left errMsg -> do
    hPutStrLn stderr ("Error: " ++ T.unpack errMsg)
    putStr usageText
    exitFailure
  Right cmd -> do
    linesOut <-
      executeCommand cmd `catch` \(FileAlreadyExists path) -> do
        hPutStrLn stderr ("Error: file already exists: " ++ path ++ " (use --force to overwrite)")
        exitFailure
    mapM_ putStrLn linesOut
