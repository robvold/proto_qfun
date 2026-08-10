module Main (main) where

import Compiler (compile)
import HQP.PrettyPrint (showProgram)
import Parser (parseTensorLang)
import System.Directory (doesFileExist)
import System.Environment
  ( getArgs,
    getProgName,
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import TypeChecker (typeCheck)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [fname] -> do
      exists <- doesFileExist fname
      if not exists
        then failure ("File not found: " ++ fname)
      else do
        s <- readFile fname
        case parseTensorLang fname s of
          Left err -> failure err
          Right prog ->
            case typeCheck prog of
              Left err -> failure ("Type error: " ++ show err)
              Right typed ->
                case compile typed of
                  Left err -> failure ("Compile error: " ++ show err)
                  Right hqp ->
                    putStrLn $
                      case showProgram hqp of
                        "" -> "-- empty HQP program"
                        shown -> shown
    _ -> do
      prog <- getProgName
      failure $ "Usage: " ++ prog ++ " FILE"
  where
    failure s = do
      hPutStrLn stderr s
      exitWith $ ExitFailure 1
