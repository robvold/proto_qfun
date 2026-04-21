module Main (main) where

import Parser (parseTensorLang)
import System.Environment
  ( getArgs,
    getProgName,
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [fname] -> do
      s <- readFile fname
      case parseTensorLang fname s of
        Left err -> hPutStrLn stderr err
        Right e -> print e 
    _ -> do
      prog <- getProgName
      failure $ "Usage: " ++ prog ++ " FILE"
  pure ()
  where
    failure s = do
      hPutStrLn stderr s
      exitWith $ ExitFailure 1

