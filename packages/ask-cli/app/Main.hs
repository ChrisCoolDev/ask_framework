module Main (main) where

import Ask.Cli (runCli)
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= runCli
