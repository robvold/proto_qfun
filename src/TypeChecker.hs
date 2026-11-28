module TypeChecker (typeCheck) where

import AST
import qualified TypedAST as TypedAST
import TypeCheck.Checker (checkDecl)
import TypeCheck.Helpers (buildDeclMap)
import TypeCheck.Error (TypeError (..))
import TypeCheck.CaseChecker (checkDeclCoverage)
import TypeCheck.LinearityChecker (checkLinearity)
import TypeCheck.Monad (TCState (..), runTC, TC, throwTC)
import Control.Monad.State
import qualified Data.Map as Map


typeCheck :: Program -> Either TypeError TypedAST.Program
typeCheck program = runTC $ do
    declMap <- buildDeclMap program
    modify (\s -> s { declerations = declMap })
    checkNoRecursion program
    decls <- mapM checkDecl (programDecls program)
    checkLinearity (TypedAST.Program decls)
    TypedAST.Program <$> mapM checkDeclCoverage decls



-----------------------------------
-- Check for recursive definitions:
-----------------------------------

checkNoRecursion :: Program -> TC ()
checkNoRecursion program =
  mapM_ (follow calls []) (map declIdentifier decls)
  where
    decls = programDecls program
    calls = callMap decls

follow :: Map.Map Identifier [Identifier] -> [Identifier] -> Identifier -> TC ()
follow callMaping stack name =
  case name `elem` stack of
    True ->
      throwTC (RecursiveDefinitionError (stack ++ [name]))
    False ->
      mapM_ step callees
  where
    callees = Map.findWithDefault [] name callMaping
    step callee = follow callMaping (stack ++ [name]) callee


-- Build a map of function calls:
---------------------------------

callMap :: [Decl] -> Map.Map Identifier [Identifier]
callMap decls =
  Map.fromList [(declIdentifier d, userCalls defined d) | d <- decls]
  where
    defined = map declIdentifier decls

userCalls :: [Identifier] -> Decl -> [Identifier]
userCalls defined decl =
  filter (`elem` defined) (concatMap (exprNames . clauseRhs) (declClauses decl))

exprNames :: Expr -> [Identifier]
exprNames (ELeftExpr le) =
  leftNames le
exprNames (ELet bindings body) =
  concatMap (exprNames . snd) bindings ++ exprNames body
exprNames (ECase scrut arms) =
  exprNames scrut ++ concatMap (exprNames . snd) arms

leftNames :: LeftExpr -> [Identifier]
leftNames (PApply callee arg) = calleeName callee : leftNames arg
leftNames (PName name) = [name]
leftNames (PCons a b) = leftNames a ++ leftNames b
leftNames (PTuple es) = concatMap leftNames es
leftNames _ = []

calleeName :: Callee -> Identifier
calleeName (CName name) = name
calleeName (CUncall callee) = calleeName callee
calleeName (CCtrl callee) = calleeName callee
calleeName (CLift callee) = calleeName callee
