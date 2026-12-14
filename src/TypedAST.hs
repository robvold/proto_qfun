module TypedAST (
  Program (..),
  Decl (..),
  FunctionTypeExpression (..),
  TypeExpr (..),
  PrimType (..),
  LeftExpr (..),
  Expr (..),
  Pattern (..),
  DataType (..),
  Builtin (..),
  Identifier,
) where

import Types (Bit)


-- | Surface identifiers (@main@, @q0@, @H@, etc.).
type Identifier = String

-- | A program is a sequence of declarations
newtype Program = Program {programDecls :: [Decl]}
  deriving (Eq, Show)

-- | A declaration is a normalized single-clause function definition.
data Decl = Decl
  { declIdentifier :: Identifier
  , declType :: FunctionTypeExpression
  , declParam :: Pattern -- Pattern of the argument
  , declRhs :: Expr
  }
  deriving (Eq, Show)

data FunctionTypeExpression
  = TNonReversibleFunctionNoArg TypeExpr
  | TNonReversibleFunction TypeExpr TypeExpr
  | TReversibleFunction TypeExpr TypeExpr
  deriving (Eq, Show)

data PrimType = TBit | TQubit  
  deriving (Eq, Show)

data TypeExpr
  = TPrim PrimType  
  | TVec TypeExpr Integer
  | TTuple [TypeExpr] -- Tuple type constructor, e.g. (Int, Int)
 deriving  (Eq, Show)

-- | Patterns: a single @LeftExpr@, or @PNoArg@ for nullary clauses (@main = …@).
data Pattern
  = PLeftExpr (LeftExpr)
  | PNoArg -- pattern matching on a no-argument function, e.g. main = ...
  deriving (Eq, Show)

-- | An operation that already exists in HQP. Aliases such as @CX@ and @CCX@ are collapsed when the call is typed.
data Builtin
  = BH
  | BI
  | BX
  | BY
  | BZ
  | BS
  | BT
  | BCNOT
  | BToffoli
  | BNot
  | BMeas
  | BMeasure
  deriving Eq

instance Show Builtin where
  show b = case b of
    BH -> "H"
    BI -> "I"
    BX -> "X"
    BY -> "Y"
    BZ -> "Z"
    BS -> "S"
    BT -> "T"
    BCNOT -> "CNOT"
    BToffoli -> "toffoli"
    BNot -> "not"
    BMeas -> "meas"
    BMeasure -> "measure"


data LeftExpr
  = PVar Identifier -- Variable name (x)
  | PCons LeftExpr LeftExpr -- list cons (x:xs)
  | PNil -- empty list []
  | PTuple [LeftExpr] -- tuple, e.g. (b0, b1)
  | PDataType DataType
  | PBuiltin Builtin LeftExpr -- H, X, CNOT, meas, and the other HQP operations
  | PAppFunction Identifier LeftExpr -- user function application, e.g. @not b@
  | PAppFunctionNoArg Identifier -- quantumTeleport
  | PQinit Integer -- qinit with a number of qubits
  | PUncall Identifier LeftExpr
  | PCtrl Identifier LeftExpr
  | PLift Identifier LeftExpr
  deriving (Eq, Show)

data DataType
  = LitBit Bit
  deriving (Eq, Show)

-- | Core expressions
data Expr
  = ELetExpr (Pattern, Expr) Expr
  | ECase Expr Expr Expr -- scrutinee, 0-arm, 1-arm
  | ELeftExpr LeftExpr
  deriving (Eq, Show)

