module TypeCheck.Error (
  TypeError (..),
  FunctionArity (..),
  ReservedNameKind (..),
) where

import AST (Identifier, TypeExpr)

data FunctionArity
  = NoArguments
  | OneArgument

data ReservedNameKind
  = ConstructorName
  | BuiltinName
  deriving (Eq, Show)

data TypeError 
  = FunctionArgumentTypeError String 
  | LinearityError String
  | DuplicateIdentifierError String
  | EmptyCaseError
  | TypeMismatchError TypeExpr TypeExpr
  | UnknownFunctionError Identifier
  | FunctionArityError Identifier FunctionArity FunctionArity
  | CannotSynthesizeError String
  | InvalidPatternError String
  | ReversibleCallError Identifier
  | ReservedNameError Identifier ReservedNameKind

instance Show TypeError where
  show (FunctionArgumentTypeError message) =
    "function argument type error: " ++ message
  show (LinearityError message) =
    "linearity error: " ++ message
  show (DuplicateIdentifierError message) =
    "duplicate identifier: " ++ message
  show EmptyCaseError =
    "case expression has no arms"
  show (TypeMismatchError expected actual) =
    "type mismatch: expected " ++ show expected ++ ", got " ++ show actual
  show (UnknownFunctionError name) =
    "unknown function: " ++ name
  show (FunctionArityError name expected actual) =
    "function " ++ name ++ " expected " ++ showArgumentCount expected
      ++ ", got " ++ showArgumentCount actual
  show (CannotSynthesizeError message) =
    "cannot synthesize type: " ++ message
  show (InvalidPatternError message) =
    "invalid pattern: " ++ message
  show (ReversibleCallError name) =
    "reversible function cannot call non-reversible function: " ++ name
  show (ReservedNameError name ConstructorName) =
    "declaration name conflicts with constructor: " ++ name
  show (ReservedNameError name BuiltinName) =
    "declaration name conflicts with builtin: " ++ name

showArgumentCount :: FunctionArity -> String
showArgumentCount NoArguments = "no arguments"
showArgumentCount OneArgument = "1 argument"
