module Compile.Error (
  CompileError (..),
) where

data CompileError
  = UnsupportedError String
  deriving (Eq)

instance Show CompileError where
  show (UnsupportedError msg) = "Unsupported: " ++ msg
