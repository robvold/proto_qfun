-- | Abstract syntax for the tensor / reversible surface language (see
-- @example_programs/*.tl@). 

module LangAst (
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

-- | Top-level binding: optional type signature and one or more clauses.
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
  = -- | Complex type constructor: For example
    TUnrev TypeExpr
  -- | TAncilla TypeExpr
  | 
    TCon Identifier
  | -- | Sized family @[\<type\>, \<nat\>]@ e.g. @[Bit, 2]@, @[Qubit, 2]@.
    TVec TypeExpr Integer
  | -- | Ordinary functional arrow @->@ (e.g. @measure@).
    TArrow TypeExpr TypeExpr
  | -- | Bidirectional / reversible arrow @\<-\>@ from the examples.
    TBidir TypeExpr TypeExpr
  | -- | Homogeneous list type @[τ]@ (e.g. @[Qubit]@, @[Bit]@).
    TList TypeExpr
  deriving  (Eq, Show)

-- Same as Left expression in RFun
data Pattern
  = PVar Identifier
  | PList [Pattern] -- pattern matching on a list ([x, y, z])
  | PCons Pattern Pattern -- pattern matching on a list (x:xs)
  deriving  (Eq, Show)

-- | @let@ binding group: each clause is a pattern and expression.
data LetBinding = LetBinding Pattern Expr
  deriving  (Eq, Show)

-- | Infix operators appearing in the examples.
data InfixOp
  = -- | Sequential composition @>>@.
    OpSeq
  | -- | Parallel / tensor @^@ on gate-like expressions.
    OpTensor
  deriving  (Eq, Show)

-- | Surface expressions. Precedence and associativity belong to the parser;
-- the tree can nest @EInfix@ arbitrarily.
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

-- Potential extensions (not in the current examples but useful later):
--
-- * @data@ / @type@ declarations and user-defined constructors with arity.
-- * Type-level variables or dependent length indices (the comments in
--   @possible_entaglement.tl@ suggest this).
-- * Guards on @case@ or pattern clauses (@| guard -> e@).
-- * Binary / fractional numeric literals for classical parameters.
-- * Annotations on @let@-bound variables, @as@-patterns, strictness.
-- * @Located Expr@ (source ranges) for diagnostics — RFUN threads positions
--   through 'Ident'; a functor wrapper is often cleaner than duplicating every
--   constructor.
-- * Separate syntactic categories for \"pure reversible core\" vs \"Program\"
--   with measurement if you want a forced elaboration boundary in the AST.
