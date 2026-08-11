-- | Lower typed tensor-language programs to HQP.
module Compiler (
  compile,
  CompileError (..),
) where

import Control.Monad.State (gets)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import Compile.Helpers (buildDeclMap)
import Compile.Inline (entryBody)
import Compile.Lower (compileExpr)
import Compile.Monad (CompState (..), flushPending, runComp, unsupported)
import HQP.QOp.Syntax (Program)
import qualified TypedAST as T

-- | Compile a typed program to an HQP @Program@.
compile :: T.Program -> Either CompileError Program
compile prog = runComp $ do
  let decls = buildDeclMap prog
  mainDecl <-
    maybe (unsupported "missing main") pure $
      Map.lookup "main" decls
  body <- entryBody decls mainDecl -- Returns its RHS after inlining/flattening.
  _ <- compileExpr decls body -- Compiles the expression to HQP.
  flushPending
  reverse <$> gets csSteps
