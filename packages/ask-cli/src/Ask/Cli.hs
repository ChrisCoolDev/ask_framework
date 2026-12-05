module Ask.Cli
  ( cliBanner
  , runCli
  ) where

import Ask.Core (askVersion)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

cliBanner :: String
cliBanner = "Ask CLI v" ++ askVersion

usageText :: String
usageText =
  unlines
    [ cliBanner
    , ""
    , "Usage: ask <command>"
    , ""
    , "Commands:"
    , "  --version, -v    Print the Ask CLI version"
    , "  help             Show this help message"
    ]

runCli :: [String] -> IO ()
runCli args = case args of
  ["--version"] -> putStrLn cliBanner
  ["-v"] -> putStrLn cliBanner
  ["help"] -> putStr usageText
  ["--help"] -> putStr usageText
  ["-h"] -> putStr usageText
  [] -> putStr usageText
  (cmd : _) -> do
    hPutStrLn stderr ("Unknown command: " ++ cmd)
    putStr usageText
    exitFailure
