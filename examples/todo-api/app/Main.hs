module Main (main) where

import Ask (askVersion)
import Ask.Db.Sqlite (sqliteDriverName)

main :: IO ()
main =
  putStrLn ("Ask v" ++ askVersion ++ " (" ++ sqliteDriverName ++ " driver ready)")
