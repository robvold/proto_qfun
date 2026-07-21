module TypeChecker (typeCheck) where

import AST (Decl (..), Expr, FunClause (..), Identifier, Program (..), FunctionTypeExpression (..), TypeExpr (..))
import qualified Data.Map as Map
import Control.Monad.State
import Control.Monad.Except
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


-- How to deal with functions that take no parameters? They are regesterd as PVar in the AST. How to handle this in the typechecker? Solved with decl list.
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

data TCState = TCState {
    declerations :: Map.Map Identifier FunctionTypeExpression,
    liveVar :: Map.Map Identifier TypeExpr, -- live variables
    killedVar :: [Identifier] -- killed variables
}


data TypeError 
  = FunctionArgumentTypeError String 
  | LienarityError String
  | AddExistingVariableError String
    deriving (Show)

type TC a = StateT TCState (Either TypeError) a

runTC :: TC a -> Either TypeError a
runTC m = evalStateT m (TCState {declerations = mempty, liveVar = mempty, killedVar = []})

throwTC :: TypeError -> TC a
throwTC = lift . Left



typeCheck :: Program -> Either TypeError Program
typeCheck program = runTC $ do
    -- Adds all declerations to the state
    let declarations = addDeclerations program
    modify (\s -> s { declerations = Map.fromList declarations })
    -- Checks all declarations
    checkedDecls <- mapM checkDecl (programDecls program)
    pure (Program checkedDecls)

addDeclerations :: Program -> [(Identifier, FunctionTypeExpression)]
addDeclerations program =
  map (\d -> (declIdentifier d, declType d)) (programDecls program)



-- "given a decl, run in the current TC context, where the declerations are already added to the state, and return the decl"
checkDecl :: Decl -> TC Decl
checkDecl decl = do
  decls <- gets declerations
  pure decl
-- checkDecl :: Decl -> Either TypeError Decl
-- checkDecl decl = do
--     -- check signature matching input
--     maybe (pure ()) Left (signatureMatch decl)
--     -- what to do with signature? Should I save it in some state?
--     -- check linear use of input parameters and live/killed variables
--     let rev = isReversible (declType decl)
--     case rev of
--         True -> checkReversibleDecl decl
--         False -> checkNonReversibleDecl decl
--     -- run two different functions depending on if the function is reversible or not
--     -- remember to check that call to non-reversible functions are only made in non-reversible functions! Need to check this!
--     --checkFunClauses <- mapM checkFunClause (declClauses decl)
--     pure decl

-- Okay, thanks. now can you tell me what to add to check that the arguments to each function clause is the same type as the function decleration? Don't change anything, just tell me what to add. Let's do it stepwise, start with easy arguments. Also, remmember functions can only have one argument (potetialy where that arguement is a tupple with multiple variables). IMportatnly just tell me using code blocks that I can copy in. Also, remember that the arguements should be stored in the liveVar map in the state. 

signatureMatch :: Decl -> Maybe TypeError
signatureMatch _decl = Nothing



isReversible :: FunctionTypeExpression -> Bool
isReversible funType =
  case funType of
    TNonReversibleFunctionNoArg _ -> False
    TNonReversibleFunction _ _ -> False
    TReversibleFunction _ _ -> True

checkReversibleDecl :: Decl -> Either TypeError Decl
checkReversibleDecl decl = do
    -- 
    -- check that the function doesn't call any non-reversible functions
    pure decl

checkNonReversibleDecl :: Decl -> Either TypeError Decl
checkNonReversibleDecl decl = do
    pure decl

checkFunClause :: FunClause -> Either TypeError FunClause
checkFunClause clause = do
  pure clause

declInputType :: FunctionTypeExpression -> Maybe TypeExpr
declInputType (TNonReversibleFunctionNoArg _) = Nothing
declInputType (TNonReversibleFunction input _) = Just input
declInputType (TReversibleFunction input _) = Just input

-- declOutputType :: FunctionTypeExpression -> TypeExpr
-- declOutputType (TNonReversibleFunctionNoArg output) = output
-- declOutputType (TNonReversibleFunction _ output) = output
-- declOutputType (TReversibleFunction _ output) = output