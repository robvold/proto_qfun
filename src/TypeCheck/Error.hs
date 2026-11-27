module TypeCheck.Error (
  TypeError (..),
  FunctionArity (..),
) where

import AST (Identifier, TypeExpr)
import Data.List (intercalate)

data FunctionArity
  = NoArguments
  | OneArgument

data TypeError 
  = FunctionArgumentTypeError String 
  | MultipleVariableUseError Identifier
  | UnusedLinearVariablesError [Identifier]
  | UnusedLinearBitsError Int
  | VariableAlreadyLiveError Identifier
  | VariableNotLiveError Identifier
  | FunctionApplicationInPatternError Identifier
  | LinearityError String -- general linearity fallback
  | DuplicateIdentifierError String
  | EmptyCaseError
  | TypeMismatchError TypeExpr TypeExpr
  | UnknownFunctionError Identifier
  | FunctionArityError Identifier FunctionArity FunctionArity
  | CannotSynthesizeError String
  | InvalidPatternError String
  | ReversibleCallError Identifier
  | ShouldBeReversibleError Identifier
  | ReversibleCardinalityError String String
  | ReservedNameError Identifier
  | InexhaustiveArms
  | OverlappingArms
  | NonEqualArmLengths [Int]
  | NotCorrectArmLengthError Integer Integer
  | ConditionalSwapErrorWithScrutunee
  | RecursiveDefinitionError [Identifier]

instance Show TypeError where
  show (FunctionArgumentTypeError message) =
    "function argument type error: " ++ message
  show (MultipleVariableUseError name) =
    "linearity error: variable used twice: " ++ name
  show (UnusedLinearVariablesError names) =
    "linearity error: unused linear variable(s): " ++ intercalate ", " names
  show (UnusedLinearBitsError count) =
    "linearity error: unused linear bits: " ++ show count
  show (VariableAlreadyLiveError name) =
    "linearity error: variable already live: " ++ name
  show (VariableNotLiveError name) =
    "linearity error: variable not live: " ++ name
  show (FunctionApplicationInPatternError name) =
    "linearity error: function application not allowed in pattern: " ++ name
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
  show (ShouldBeReversibleError name) =
    "function " ++ name ++ " only uses reversible operations and is therfore a reversible function, declare it with <-> instead"
  show (ReversibleCardinalityError inp out) =
    "reversible function input/output must span the same space size: "
      ++ inp
      ++ " vs "
      ++ out
  show (ReservedNameError name) =
    "declaration name conflicts with builtin: " ++ name
  show InexhaustiveArms =
    "patterns are not exhaustive"
  show OverlappingArms =
    "arms overlap"
  show (NonEqualArmLengths lengths) =
    "patterns have non-equal lengths: " ++ intercalate ", " (map show lengths)
  show (NotCorrectArmLengthError expected actual) =
    "pattern has length " ++ show actual ++ " but expected " ++ show expected
  show ConditionalSwapErrorWithScrutunee =
    "conditional swap error with scrutunee, scrutunee cannot be conditionally swapped"
  show (RecursiveDefinitionError names) =
    "recursive definition: " ++ intercalate ", " names

showArgumentCount :: FunctionArity -> String
showArgumentCount NoArguments = "no arguments"
showArgumentCount OneArgument = "1 argument"
