-- | Abstract syntax for the tensor / reversible surface language (see
-- @example_programs/*.tl@). 
module AST (
  Identifier,
  Program (..),
  Decl (..),
  FunClause (..),
  TypeExpr (..),
  Expr (..),
  Pattern (..),
  LetBinding (..),
  InfixOp (..),
) where

-- | Surface identifiers (@main@, @q0@, @H@, etc.).
type Identifier = String

-- | A program is a sequence of declarations
newtype Program = Program {programDecls :: [Decl]}
  deriving  (Eq, Show)

-- | A declaration is a function definition
data Decl = Decl
  { declIdentifier :: Identifier
  , declType :: TypeExpr
  , declClauses :: [FunClause]
  }
  deriving  (Eq, Show)

-- | One equation: formal parameters (patterns) and right-hand side.
data FunClause = FunClause
  { clauseParams :: [Pattern]
  , clauseRhs :: Expr
  }
  deriving  (Eq, Show)

data TypeExpr
  = TUnrev TypeExpr -- Unrev TypeExpr is equal to () -> TypeExpr
  | TConstructor Identifier
  | TVec TypeExpr Integer
  | TNonReversibleFunction TypeExpr TypeExpr
  | TReversibleFunction TypeExpr TypeExpr
  | TList TypeExpr
  | TMultiArg [TypeExpr] -- Multi-argument type constructor, e.g. Int,Int
  | TParen TypeExpr
  -- | TAncilla TypeExpr -- Not sure if this is needed at the moment
  -- | TPolymorphic Identifier -- Polymorphic type constructor, e.g. a -> a
  deriving  (Eq, Show)


-- Same as Left expression in RFun
data Pattern
  = PVar Identifier
  | PList [Pattern] -- pattern matching on a list ([x, y, z])
  | PCons Pattern Pattern -- pattern matching on a list (x:xs)
  | PInteger Integer -- pattern matching on an integer
  deriving  (Eq, Show)

-- | @let@ binding group: each clause is a pattern and expression.
data LetBinding = LetBinding Pattern Expr
  deriving  (Eq, Show)

data InfixOp
  = OpSeq
  | OpTensor
  deriving  (Eq, Show)

-- | Surface expressions
data Expr
  = EVar Identifier
  | ELit Integer
  | EApp Expr Expr
  | ELet [LetBinding] Expr -- Exp representing the expression after "in" 
  | ECase Expr [(Pattern, Expr)] -- Case expression
  | EInfix InfixOp Expr Expr
  | EList [Expr]
  | EParen Expr
  deriving (Eq, Show)


-- Maybe add in the future:
-- guards on case expressions
-- Possibilty to add sum and product types
-- Tupples in the language
-- Possible other changes to the language from RFun