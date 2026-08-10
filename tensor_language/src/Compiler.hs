-- | Lower typed tensor-language programs to HQP.
-- Phase 1: skeleton only — returns an empty program until real lowering lands.
module Compiler (
  compile,
  CompileError (..),
) where

import HQP.QOp.Syntax (Program)
import qualified TypedAST as T

data CompileError
  = UnsupportedError String
  deriving (Eq)

instance Show CompileError where
  show (UnsupportedError msg) = "Unsupported: " ++ msg

-- | Compile a typed program to an HQP @Program@.
-- Currently a stub: always succeeds with @[]@.
compile :: T.Program -> Either CompileError Program
compile _ = Right []
