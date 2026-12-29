-- | Lower typed Proto QFun programs to HQP.
module Compiler (
  compile,
  CompileError (..),
) where

import Control.Monad.State (gets)
import qualified Data.Map as Map
import Compile.Error (CompileError (..))
import Compile.Lower (compileExpr)
import Compile.Monad (
  buildDeclMap,
  Comp,
  CompState (..),
  flushPending,
  runComp,
  throwC
  )
import HQP.QOp.Syntax (Program, Step(..))
import HQP.QOp.Simplify (cleanop)
import qualified TypedAST as T

-- | Compile a typed program to an HQP @Program@.
compile :: T.Program -> Either CompileError Program
compile prog = runComp $ do
  let decls = buildDeclMap prog
  mainDecl <-
    maybe (throwC MissingMainError) pure $
      Map.lookup "main" decls
  body <- mainBody mainDecl
  _ <- compileExpr decls body
  flushPending
  map cleanStep . reverse <$> gets csSteps

-- | Require @main@ to be a nullary declaration, and return its body
mainBody :: T.Decl -> Comp T.Expr
mainBody decl = case T.declParam decl of
  T.PNoArg -> pure (T.declRhs decl)
  _ -> throwC MainNotNullaryError

cleanStep :: Step -> Step
cleanStep (Unitary u) = Unitary (cleanop u)
cleanStep step = step
