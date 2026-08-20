module Main (main) where

import Compile.Eval (evalOutcomes, evalProgram)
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
    ["--print", fname] -> runFile fname True
    [fname] -> runFile fname False
    _ -> do
      prog <- getProgName
      failure $ "Usage: " ++ prog ++ " [--print] FILE"

runFile :: FilePath -> Bool -> IO ()
runFile fname dumpIr = do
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
                  if dumpIr
                    then
                      putStrLn $
                        case showProgram hqp of
                          "" -> "-- empty HQP program"
                          shown -> shown
                    else case evalProgram hqp of
                      Left err -> failure ("Eval error: " ++ err)
                      Right result ->
                        putStrLn (formatOutcomes (evalOutcomes result))

formatOutcomes :: [Bool] -> String
formatOutcomes [] = "outcomes: (none)"
formatOutcomes bs =
  "outcomes: " ++ unwords [if b then "1" else "0" | b <- bs]

failure :: String -> IO a
failure s = do
  hPutStrLn stderr s
  exitWith $ ExitFailure 1
