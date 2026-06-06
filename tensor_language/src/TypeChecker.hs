module TypeChecker(typeCheck) where

import AST (Decl (..), Expr, FunClause (..), Program (..), FunctionTypeExpression (..))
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
-- Check that branches in case expressions are exhaustive and orthogonal

-- TODO:
-- When finished, check that the typechecker is sound and complete.
-- - Soundness: If the typechecker accepts a program, then the program is type correct.
-- - Completeness: If the program is type correct, then the typechecker accepts it. Not normal in practice.
-- When finished, check if there is something I have forgotten.

-- First TC checks:
-- Check signature matching the variables of the function type
--      Check that the sizes of the lists in the argument match the sizes of the lists in the function type.
--      Check that for reversible functions, the list sizes remain constant.
-- Within clauses should you check linearity with using live/killed then error if used twice or not used at all, by storing the variable in a map on monadic style.
-- Check that qinit is only used in non-reversible functions.
-- Check that branches in case expressions are exhaustive and orthogonal.


-- How to deal with functions that take no parameters? They are regesterd as PVar in the AST. How to handle this in the typechecker?
-- How to solve that the main function calls functions defined later in the program? This is mainly relevant for running/interpreting the program.

type TCError = String

typeCheck :: Program -> Either TCError Program
typeCheck program = do
    checkDecls <- mapM checkDecl (programDecls program)
    pure (Program checkDecls)

checkDecl :: Decl -> Either TCError Decl
checkDecl decl = do
    -- check signature matching input
    maybe (pure ()) Left (signatureMatch decl)
    -- what to do with signature? Should I save it in some state?
    -- check linear use of input parameters and live/killed variables
    let rev = isReversible (declType decl)
    case rev of
        True -> checkReversibleDecl decl
        False -> checkNonReversibleDecl decl
    -- run two different functions depending on if the function is reversible or not
    -- remember to check that call to non-reversible functions are only made in non-reversible functions! Need to check this!
    --checkFunClauses <- mapM checkFunClause (declClauses decl)
    pure decl

signatureMatch :: Decl -> Maybe TCError
signatureMatch _decl = Nothing



isReversible :: FunctionTypeExpression -> Bool
isReversible funType = 
    case funType of
        TNonReversibleFunctionNoArg _ -> False
        TNonReversibleFunction _ _ -> False
        TReversibleFunction _ _ -> True

checkReversibleDecl :: Decl -> Either TCError Decl
checkReversibleDecl decl = do
    -- 
    -- check that the function doesn't call any non-reversible functions
    pure decl

checkNonReversibleDecl :: Decl -> Either TCError Decl
checkNonReversibleDecl decl = do
    pure decl

checkFunClause :: FunClause -> Either TCError FunClause
checkFunClause clause = do
    pure clause