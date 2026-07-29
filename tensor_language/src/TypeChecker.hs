module TypeChecker (typeCheck) where

import AST (Decl (..), Identifier, Program (..), FunctionTypeExpression)
import qualified TypedAST as TypedAST
import TypeCheck.Check (checkDecl)
import TypeCheck.Elaborate (elabProgram)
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
--    You shouldn't be able to pattern match on qubits, or lists of qubits.

-- TODO:
-- When finished, check that the typechecker is sound (conmpleteness is not needed, or maybe not even possible).
-- - Soundness: If the typechecker accepts a program, then the program is type correct, and the program will terminate.
-- - Completeness: If the program is type correct, then the typechecker accepts it. Not normal in practice.
-- When finished, check if there is something I have forgotten.

-- First TC checks:
-- Check signature matching the variables of the function type
--      Check that the sizes of the lists in the argument match the sizes of the lists in the function type.
--      Check that for reversible functions, the list sizes remain constant.
-- Within clauses should you check linearity with using live/killed then error if used twice or not used at all, by storing the variable in a map on monadic style.
-- Check that qinit is only used in non-reversible functions.
-- Check that branches in case expressions are exhaustive and orthogonal.
-- check that function calls are supplied with the correct number/type of arguments.


-- How to deal with functions that take no parameters? They are regesterd as PName in the AST. How to handle this in the typechecker? Solved with decl list.
-- How to solve that the main function calls functions defined later in the program? This is mainly relevant for running/interpreting the program.

-- Hmm:
-- Det kan lønne seg med typedAST, som bygges over tid, 
-- Vurder om jeg skal gå tilbake med at det ikke finnes functionner uten argumenter. Det er bare main som kan ha en egen constructør i AST. De andre kan ha () som arg, blir lettere å type-checke muligens? Men kanskje ikke verdt det


-- Husk:
-- Vector(sized-list) er subtype til list
-- RFun has no Qubit[3]. You must unify TVec elem n with patterns like [q0,q1,q2] (length 3). That is still structural unification with an Integer field.

-- Avgjørelse tatt idag 14.07.2026:
-- Del det opp med en hoved sjekk som sjekker enkelt deler av programmet.
-- Steg:
-- 1. Sjekk at type signaturen matcher, argumentene i alle func-clauses.
-- Dersom input er tupple, må argumentet enten være en enkel var-navn, eller en (a,b), der a og b matcher typen til func
-- 2. Sjekk at funksjonene er lineære, og at qinit kun brukes i non-reversible funksjoner.
-- For å sjekke linear bruk av variabler, brukes samme live, killed strategi som i RFuns typechecker.

typeCheck :: Program -> Either TypeError TypedAST.Program
typeCheck program = runTC $ do
    -- Adds all declerations to the state
    let declarations = addDeclerations program
    modify (\s -> s { declerations = Map.fromList declarations })
    -- Phase 1: check clause patterns against signatures
    _ <- mapM checkDecl (programDecls program)
    -- Phase 2: elaborate surface AST → TypedAST
    elabProgram program

addDeclerations :: Program -> [(Identifier, FunctionTypeExpression)]
addDeclerations program =
  map (\d -> (declIdentifier d, declType d)) (programDecls program)
