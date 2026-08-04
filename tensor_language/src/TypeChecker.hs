module TypeChecker (typeCheck) where

import AST (Decl (..), Identifier, Program (..), FunctionTypeExpression)
import qualified TypedAST as TypedAST
import TypeCheck.Check (checkDecl)
import TypeCheck.Monad (TCState (..), TypeError (..), runTC)
import qualified Data.Map as Map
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
    -- Adds all declerations to the state
    let declarations = addDeclerations program
    modify (\s -> s { declerations = Map.fromList declarations })
    -- Check + elab each decl to TypedAST
    TypedAST.Program <$> mapM checkDecl (programDecls program)

addDeclerations :: Program -> [(Identifier, FunctionTypeExpression)]
addDeclerations program =
  map (\d -> (declIdentifier d, declType d)) (programDecls program)
