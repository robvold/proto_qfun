module TypeCheck.LinearityChecker (
  checkLinearity,
) where

import AST (Identifier)
import qualified TypedAST as T
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TCState (..), TC, throwTC)
import Control.Monad (when, unless)
import Control.Monad.State (gets, modify)
import Data.List (intercalate)

-- Walk TypedAST after check/elab; all binders are linear.
checkLinearity :: T.Program -> TC ()
checkLinearity (T.Program decls) =
  mapM_ checkDeclLin decls

checkDeclLin :: T.Decl -> TC ()
checkDeclLin decl =
  mapM_ checkClauseLin (T.declClauses decl)

checkClauseLin :: T.FunClause -> TC ()
checkClauseLin clause = do
  resetLiveState
  bindPattern (T.clauseParams clause)
  checkExpr (T.clauseRhs clause)
  assertNoUnused

resetLiveState :: TC ()
resetLiveState =
  modify (\s -> s { liveVar = [], killedVar = [] })

addLive :: Identifier -> TC ()
addLive name = do
  lives <- gets liveVar
  when (name `elem` lives) $
    throwTC (LinearityError ("variable already live: " ++ name))
  modify $ \s ->
    s
      { liveVar = name : liveVar s
      , killedVar = filter (/= name) (killedVar s)
      }

useVar :: Identifier -> TC ()
useVar name = do
  lives <- gets liveVar
  killed <- gets killedVar
  if name `elem` killed
    then throwTC (LinearityError ("variable used twice: " ++ name))
    else
      if name `elem` lives
        then
          modify $ \s ->
            s
              { liveVar = filter (/= name) (liveVar s)
              , killedVar = name : killedVar s
              }
        else
          throwTC (LinearityError ("variable not live: " ++ name))

assertNoUnused :: TC ()
assertNoUnused = do
  lives <- gets liveVar
  unless (null lives) $
    throwTC $
      LinearityError $
        "unused linear variable(s): " ++ intercalate ", " lives

--------------------------------------------------------------------------------
-- Bind patterns (names only)
--------------------------------------------------------------------------------

bindPattern :: T.Pattern -> TC ()
bindPattern T.PNoArg = pure ()
bindPattern (T.PLeftExpr le) = bindLeft le

bindLeft :: T.LeftExpr -> TC ()
bindLeft (T.PVar name) = addLive name
bindLeft (T.PCons h t) = bindLeft h >> bindLeft t
bindLeft T.PNil = pure ()
bindLeft (T.PTuple es) = mapM_ bindLeft es
bindLeft (T.PDataType _) = pure ()
bindLeft _ = throwTC (LinearityError "function application in pattern")


--------------------------------------------------------------------------------
-- Walk expressions / left-expressions (consume on PVar)
--------------------------------------------------------------------------------

checkExpr :: T.Expr -> TC ()
checkExpr (T.ELeftExpr le) =
  checkLeft le
checkExpr (T.ELetExpr bindings body) = do
  mapM_ checkLetBinding bindings
  checkExpr body
checkExpr (T.ECase scrut arms) = do -- TODO: Extra check this code.  
  checkExpr scrut
  liveAfter <- gets liveVar
  killedAfter <- gets killedVar
  mapM_ (checkCaseArm liveAfter killedAfter) arms
  -- Each arm consumed every var that was live after the scrutinee.
  modify $ \s ->
    s
      { liveVar = []
      , killedVar = liveAfter ++ killedAfter
      }

checkLetBinding :: (T.Pattern, T.Expr) -> TC ()
checkLetBinding (pat, rhs) = do
  checkExpr rhs
  bindPattern pat

checkCaseArm :: [Identifier] -> [Identifier] -> (T.LeftExpr, T.Expr) -> TC ()
checkCaseArm liveAfter killedAfter (pat, body) = do
  modify $ \s -> s { liveVar = liveAfter, killedVar = killedAfter }
  bindLeft pat
  checkExpr body
  assertNoUnused

checkLeft :: T.LeftExpr -> TC ()
checkLeft (T.PVar name) = useVar name
checkLeft (T.PCons h t) = checkLeft h >> checkLeft t
checkLeft T.PNil = pure ()
checkLeft (T.PTuple es) = mapM_ checkLeft es
checkLeft (T.PDataType _) = pure ()
checkLeft (T.PAppFunction _ arg) = checkLeft arg
checkLeft (T.PAppFunctionNoArg _) = pure ()

-- TODO: Tenk på senere
-- Kan man duplisere klassisk data?
