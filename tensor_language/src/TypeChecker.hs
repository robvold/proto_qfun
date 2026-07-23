module TypeChecker (typeCheck) where

import AST (Decl (..), Expr, FunClause (..), Identifier, Program (..), FunctionTypeExpression (..), TypeExpr (..), Pattern (..), LeftExpr (..))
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
  | DuplicateIdentifierError String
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
  _ <- mapM (checkFunClause (declInputType (declType decl))) (declClauses decl)
  pure decl


checkFunClause :: Maybe TypeExpr -> FunClause -> TC FunClause
checkFunClause inputType clause = do
  resetLiveState
  bindPattern inputType (clauseParams clause) -- Here the input is stored in the liveVar map
  -- later: check clauseRhs for linearity / types using liveVar
  pure clause

declInputType :: FunctionTypeExpression -> Maybe TypeExpr
declInputType (TNonReversibleFunctionNoArg _) = Nothing
declInputType (TNonReversibleFunction input _) = Just input
declInputType (TReversibleFunction input _) = Just input

-- declOutputType :: FunctionTypeExpression -> TypeExpr
-- declOutputType (TNonReversibleFunctionNoArg output) = output
-- declOutputType (TNonReversibleFunction _ output) = output
-- declOutputType (TReversibleFunction _ output) = output

addLiveVar :: Identifier -> TypeExpr -> TC ()
addLiveVar name ty = do
  lives <- gets liveVar
  decls <- gets declerations
  case (Map.lookup name lives, Map.lookup name decls) of
    (Just _, _) -> throwTC (DuplicateIdentifierError ("variable already live: " ++ name))
    (_, Just _) -> throwTC (DuplicateIdentifierError ("variable name same as function name: " ++ name))
    (Nothing, Nothing) -> modify (\s -> s { liveVar = Map.insert name ty (liveVar s) })

-- Resets state. Used after each function clause is checked.
resetLiveState :: TC ()
resetLiveState =
  modify (\s -> s { liveVar = mempty, killedVar = [] })


-- Match clause pattern against the function's input type (Nothing = nullary).
bindPattern :: Maybe TypeExpr -> Pattern -> TC ()
bindPattern Nothing PNoArg =
  pure ()
bindPattern Nothing _ =
  throwTC (FunctionArgumentTypeError "nullary function must use a no-argument pattern")
bindPattern (Just _) PNoArg =
  throwTC (FunctionArgumentTypeError "function with an input type cannot use a no-argument pattern")
bindPattern (Just expectedType) pat =
  bindTypePattern expectedType pat

-- Strip outer Pattern and match against a concrete type.
bindTypePattern :: TypeExpr -> Pattern -> TC ()
bindTypePattern (TParen ty) pat =
  bindTypePattern ty pat
bindTypePattern expectedType (PLeftExpr (PParen pat)) =
  bindTypePattern expectedType pat
bindTypePattern expectedType (PLeftExpr le) =
  bindLeftPattern expectedType le
bindTypePattern _ PNoArg =
  throwTC (FunctionArgumentTypeError "unexpected no-argument pattern")

-- Match a LeftExpr pattern against a concrete type.
bindLeftPattern :: TypeExpr -> LeftExpr Pattern -> TC ()
-- Any type can be bound to a single variable (Qubit, Bit, Int, tuple, ...).
bindLeftPattern expectedType (PVar name) =
  addLiveVar name expectedType
-- ()
bindLeftPattern TEmptyType PEmptyType =
  pure ()
bindLeftPattern TEmptyType _ =
  throwTC (FunctionArgumentTypeError "expected empty pattern ()")
bindLeftPattern _ PEmptyType =
  throwTC (FunctionArgumentTypeError "() pattern used at non-() type")
-- Tuple: one argument that is a tuple of sub-patterns.
bindLeftPattern (TTuple tys) (PTuple pats)
  | length tys == length pats =
      mapM_ (uncurry bindTypePattern) (zip tys pats) -- uncurry lets bindTypePattern (which takes two arguments) be used with each (ty, pat) pair from zip tys pats.
  | otherwise =
      throwTC (FunctionArgumentTypeError "tuple pattern has wrong arity")
bindLeftPattern (TTuple _) _ =
  throwTC (FunctionArgumentTypeError "expected a tuple pattern")
bindLeftPattern _ (PTuple _) =
  throwTC (FunctionArgumentTypeError "tuple pattern used at non-tuple type")
-- Lists / sized vectors: leave for later.
bindLeftPattern _ (PCons _ _) =
  throwTC (FunctionArgumentTypeError "list patterns not supported yet")
bindLeftPattern _ PNil =
  throwTC (FunctionArgumentTypeError "list patterns not supported yet")
bindLeftPattern (TVec _ _) _ =
  throwTC (FunctionArgumentTypeError "vector types not supported yet")
bindLeftPattern (TPolymorphicVec _) _ =
  throwTC (FunctionArgumentTypeError "polymorphic vector types not supported yet")
bindLeftPattern (TConstructor "Int") (PLit _) =
  pure ()   -- no live binding
bindLeftPattern (TConstructor "Bit") (PLit n)
  | n == 0 || n == 1 =
      pure ()
  | otherwise =
      throwTC (FunctionArgumentTypeError "Bit literal must be 0 or 1")
bindLeftPattern _ (PLit _) =
  throwTC (FunctionArgumentTypeError "literal pattern at incompatible type")
-- Catch-all (e.g. constructor type with a non-var pattern).
bindLeftPattern _ _ =
  throwTC (FunctionArgumentTypeError "pattern does not match expected type")
-----------------
-- Old code:
-----------------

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

-- signatureMatch :: Decl -> Maybe TypeError
-- signatureMatch _decl = Nothing

-- isReversible :: FunctionTypeExpression -> Bool
-- isReversible funType =
--   case funType of
--     TNonReversibleFunctionNoArg _ -> False
--     TNonReversibleFunction _ _ -> False
--     TReversibleFunction _ _ -> True

-- checkReversibleDecl :: Decl -> Either TypeError Decl
-- checkReversibleDecl decl = do
--     -- 
--     -- check that the function doesn't call any non-reversible functions
--     pure decl

-- checkNonReversibleDecl :: Decl -> Either TypeError Decl
-- checkNonReversibleDecl decl = do
--     pure decl

-- checkFunClause :: FunClause -> Either TypeError FunClause
-- checkFunClause clause = do
--  pure clause