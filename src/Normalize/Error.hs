module Normalize.Error (
  NormalizeError (..),
) where

import AST (Identifier)

data NormalizeError
  = EmptyDeclClauses Identifier
  | InvalidClauseArity Identifier
  | EmptyCase
  | InvalidCasePattern String
  deriving (Eq)


instance Show NormalizeError where
  show (EmptyDeclClauses name) = "Empty declaration clauses for " ++ show name
  show (InvalidClauseArity name) = "Invalid clause arity for " ++ show name
  show EmptyCase = "Empty case"
  show (InvalidCasePattern pattern) = "Invalid case pattern: " ++ pattern