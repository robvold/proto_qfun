-- | Abstract syntax for the tensor / reversible surface language (see
-- @example_programs/*.tl@). 
module TypedAST (
  Identifier,
  Program (..),
  Decl (..),
  FunClause (..),
  FunctionTypeExpression (..),
  TypeExpr (..),
  PrimType (..),
  LeftExpr (..),
  Expr (..),
  Pattern (..),
  DataType (..),
) where

import Types (Bit, Nat (..))


-- | Surface identifiers (@main@, @q0@, @H@, etc.).
type Identifier = String

-- | A program is a sequence of declarations
newtype Program = Program {programDecls :: [Decl]}
  deriving (Eq, Show)

-- | A declaration is a function definition
data Decl = Decl
  { declIdentifier :: Identifier
  , declType :: FunctionTypeExpression
  , declClauses :: [FunClause]
  }
  deriving (Eq, Show)

-- | One equation: formal parameter pattern and right-hand side.
data FunClause = FunClause
  { clauseParams :: Pattern
  , clauseRhs :: Expr
  }
  deriving (Eq, Show)

data FunctionTypeExpression
  = TNonReversibleFunctionNoArg TypeExpr -- nullary non-reversible decl, e.g. @main :: Program@ or @f :: (Bit, Qubit)@
  | TNonReversibleFunction TypeExpr TypeExpr
  | TReversibleFunction TypeExpr TypeExpr
  deriving (Eq, Show)

data PrimType = TProgram | TNat | TBit | TQubit  
  deriving (Eq, Show)

data TypeExpr
  = TConstructor PrimType  
  | TVec TypeExpr Integer
  | TPolymorphicVec TypeExpr
  | TTuple [TypeExpr] -- Tuple type constructor, e.g. (Int, Int)
 deriving  (Eq, Show)

-- | Patterns: a single @LeftExpr@, or @PNoArg@ for nullary clauses (@main = …@).
data Pattern
  = PLeftExpr (LeftExpr)
  | PNoArg -- pattern matching on a no-argument function, e.g. main = ...
  deriving (Eq, Show)

data LeftExpr
  = PVar Identifier -- Variable name (x)
  | PCons LeftExpr LeftExpr -- list cons (x:xs)
  | PNil -- empty list []
  | PTuple [LeftExpr] -- tuple, e.g. (b0, b1)
  | PDataType DataType
  | PApplyConstructor Identifier LeftExpr -- Constructor application, e.g. @S x@
  | PApplyFunction Identifier LeftExpr -- Function application in left position, e.g. list cell @meas q@
  deriving (Eq, Show)

data DataType
  = LitNat Nat
  | LitBit Bit
  -- | LitQubit ...    -- later, if needed
  deriving (Eq, Show)

-- | Surface expressions
data Expr
  = EAppFunction Identifier Expr -- Function application, e.g. @CNOT [q1, q2]@ or @I q2'@
  | EAppFunctionNoArg Identifier -- quantumTeleport
  | ELetExpr [(Pattern, Expr)] Expr
  | ECase Expr [(Pattern, Expr)] -- case arm patterns are patterns (usually @PLeftExpr@)
  | ELeftExpr (LeftExpr) -- variables, literals, lists, tuples
  deriving (Eq, Show)


-- TODO:
-- Remove any duplicates from the untyped AST.
-- Do this after TC is done.

-- From Old TypedAST.hs:
-- -- | A fully checked program with input/output types recorded on each declaration.
-- newtype TypedProgram = TypedProgram {typedProgramDecls :: [TypedDecl]}
--   deriving (Eq, Show)

-- -- | A declaration whose clause parameter patterns match its declared input type.
-- data TypedDecl = TypedDecl
--   { typedDeclOrigin :: Decl
--   , typedInput :: Maybe TypeExpr
--   , typedOutput :: TypeExpr
--   }
--   deriving (Eq, Show)
