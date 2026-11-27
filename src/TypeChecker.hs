module TypeChecker (typeCheck) where

import AST (Program (..))
import qualified TypedAST as TypedAST
import TypeCheck.Checker (checkDecl)
import TypeCheck.Helpers (buildDeclMap)
import TypeCheck.Error (TypeError (..))
import TypeCheck.CaseChecker (checkDeclCoverage)
import TypeCheck.LinearityChecker (checkLinearity)
import TypeCheck.Monad (TCState (..), runTC)
import Control.Monad.State


typeCheck :: Program -> Either TypeError TypedAST.Program
typeCheck program = runTC $ do
    declMap <- buildDeclMap program
    modify (\s -> s { declerations = declMap })
    -- Check + elab each decl to TypedAST
    decls <- mapM checkDecl (programDecls program)
    checkLinearity (TypedAST.Program decls)
    TypedAST.Program <$> mapM checkDeclCoverage decls
