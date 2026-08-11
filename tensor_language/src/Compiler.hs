-- | Lower typed tensor-language programs to HQP.
module Compiler (
  compile,
  CompileError (..),
) where

import Control.Monad.State (gets)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import Compile.Helpers (buildDeclMap)
import Compile.Lower (compileExpr)
import Compile.Monad (Comp, CompState (..), flushPending, runComp, unsupported)
import HQP.QOp.Syntax (Program)
import qualified TypedAST as T

-- | Compile a typed program to an HQP @Program@.
compile :: T.Program -> Either CompileError Program
compile prog = runComp $ do
  let decls = buildDeclMap prog
  mainDecl <-
    maybe (unsupported "missing main") pure $
      Map.lookup "main" decls
  body <- mainBody mainDecl
  _ <- compileExpr decls body
  flushPending
  reverse <$> gets csSteps

-- | Require @main@ to be a single nullary clause; return its RHS.
mainBody :: T.Decl -> Comp T.Expr
mainBody decl = case T.declClauses decl of
  [T.FunClause {T.clauseParams = T.PNoArg, T.clauseRhs = rhs}] ->
    pure rhs
  _ ->
    unsupported "main (or entry) must be a single nullary clause"
