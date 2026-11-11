module Compile.Error (
  CompileError (..),
  ValueKind (..),
) where

import TypedAST (Identifier)

-- | Kind of a lowering value (not a source type).
data ValueKind
  = KindWires
  | KindBits
  | KindNat
  | KindTuple
  deriving (Eq)

data CompileError
  = MissingMainError
  | MainNotNullaryError
  | UnboundVariableError Identifier
  | UnknownFunctionError Identifier
  | RebindingVariableError Identifier
  | FunctionArityError Identifier String
  | InvalidOpError String -- gates / qinit / measure
  | InvalidPatternError String
  | InvalidCaseError String
  | CompileBugError String
  | MeasurementError String
  | LiteralError String
  | UnsupportedError String -- planned feature, not implemented yet
  deriving (Eq)



instance Show CompileError where
  show MissingMainError =
    "missing main"
  show MainNotNullaryError =
    "main (or entry) must be a single nullary clause"
  show (UnboundVariableError name) =
    "unbound variable: " ++ name
  show (UnknownFunctionError name) =
    "unknown function: " ++ name
  show (RebindingVariableError name) =
    "rebinding variable: " ++ name
  show (FunctionArityError name msg) =
    "function " ++ name ++ " " ++ msg
  show (InvalidOpError msg) =
    msg
  show (InvalidPatternError msg) =
    "invalid pattern: " ++ msg
  show (InvalidCaseError msg) =
    "invalid case: " ++ msg
  show (CompileBugError msg) =
    "compiler bug: " ++ msg
  show (UnsupportedError msg) =
    "unsupported: " ++ msg
  show (MeasurementError msg) =
    "measurement error: " ++ msg
  show (LiteralError msg) =
    "literal error: " ++ msg
