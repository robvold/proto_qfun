module Main (main) where

import Compile.Eval (evalOutcomes, evalProgram)
import Compiler (compile)
import HQP.PrettyPrint (showProgram)
import HQP.QOp.Syntax (Program) 
import Normalize.Normalizer (normalize)
import Normalize.Error (NormalizeError)
import Parser (parseProtoQfun)
import System.Directory (doesFileExist)
import System.Environment
  ( getArgs,
    getProgName,
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import TypeChecker (typeCheck)
import Control.Monad
import Data.Bifunctor (first)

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
runFile fname printCirc = do
  exists <- doesFileExist fname
  unless exists $ failure ("File not found: " ++ fname)
  source <- readFile fname
  prog <- finish $ parseProtoQfun fname source
  norm <- finish $ first (\e -> "Normalize error: " ++ show e) (normalize prog)
  typed <- finish $ first (\e -> "Type error: " ++ show e) (typeCheck norm)
  hqp <- finish $ first (\e -> "Compile error: " ++ show e) (compile typed)
  putStrLn =<< resultText printCirc hqp

resultText :: Bool -> Program -> IO String
resultText True hqp = pure $ case showProgram hqp of
  "" -> "-- empty HQP program"
  shown -> shown
resultText False [] = pure (formatOutcomes [])
resultText False hqp = do
  result <- finish $ first ("Eval error: " ++) (evalProgram hqp)
  pure (formatOutcomes (evalOutcomes result))

finish :: Either String a -> IO a
finish (Right x) = pure x
finish (Left err) = failure err

formatOutcomes :: [Bool] -> String
formatOutcomes [] = "outcomes: (none)"
formatOutcomes bs =
  "outcomes: " ++ unwords [if b then "1" else "0" | b <- bs]

failure :: String -> IO a
failure s = do
  hPutStrLn stderr s
  exitWith $ ExitFailure 1
