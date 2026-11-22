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
-- RFun type checker:

-- The typechecker enforces three static properties that make that plausible:
-- Linearity: Linear variables are used exactly once (consumed when read).
-- Ancillae: Some arguments are read but restored unchanged across a call.
-- Type consistency: Signatures, patterns, and bodies agree on types.


----------------------------------------------------------------------------------

-- What my checker needs to do:
-- check signature matching
-- Check Linearity
-- Check Totality
-- Check that branches in case expressions are exhaustive and orthogonal, see Pattern coverage analysis or (anti-)unification.
--    Pattern matrices (classic algorithm)Used in Haskell (Wadler / Maranget-style pattern match exhaustiveness).
-- When finished, check that the typechecker is sound (conmpleteness is not needed, or maybe not even possible).
-- - Soundness: If the typechecker accepts a program, then the program is type correct, and the program will terminate.
-- - Completeness: If the program is type correct, then the typechecker accepts it. Not normal in practice.

-- Husk:
-- Vector(sized-list) er subtype til list


typeCheck :: Program -> Either TypeError TypedAST.Program
typeCheck program = runTC $ do
    declMap <- buildDeclMap program
    modify (\s -> s { declerations = declMap })
    -- Check + elab each decl to TypedAST
    decls <- mapM checkDecl (programDecls program)
    checkLinearity (TypedAST.Program decls)
    TypedAST.Program <$> mapM checkDeclCoverage decls
