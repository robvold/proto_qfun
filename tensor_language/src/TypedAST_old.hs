-- File not used yet, but kept for future reference.



-- | Type-annotated AST produced by the typechecker after signature matching.
module TypedAST (
  TypedProgram (..),
  TypedDecl (..),
) where

import AST (Decl, TypeExpr)

-- | A fully checked program with input/output types recorded on each declaration.
newtype TypedProgram = TypedProgram {typedProgramDecls :: [TypedDecl]}
  deriving (Eq, Show)

-- | A declaration whose clause parameter patterns match its declared input type.
data TypedDecl = TypedDecl
  { typedDeclOrigin :: Decl
  , typedInput :: Maybe TypeExpr
  , typedOutput :: TypeExpr
  }
  deriving (Eq, Show)
