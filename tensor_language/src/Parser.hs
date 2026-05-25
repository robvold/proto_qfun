module Parser (parseTensorLang) where

import AST
  ( Decl (..),
    Expr (..),
    FunClause (..),
    FunctionTypeExpression (..),
    Identifier,
    LeftExpr (..),
    Pattern (..),
    Program (..),
    TypeExpr (..),
    listExpr,
    listLeftExpr,
    tupleExpr,
    tupleLeftExpr,
  )
import Control.Applicative ((<|>), empty)
import Control.Monad (void, when)
import Control.Monad.Combinators.Expr (Operator (..), makeExprParser)
import Data.Char (isAlpha, isAlphaNum)
import Data.Void (Void)
import Text.Megaparsec
  ( Parsec,
    choice,
    chunk,
    eof,
    errorBundlePretty,
    lookAhead,
    many,
    notFollowedBy,
    parse,
    satisfy,
    some,
    try,
  )
import Text.Megaparsec.Char (spaceChar)
import Text.Megaparsec.Char.Lexer (decimal, signed, skipLineComment, space)

type Parser = Parsec Void String

horizontalSpace :: Parser ()
horizontalSpace = void $ many (satisfy (\c -> c == ' ' || c == '\t'))

-- | Skip whitespace and line comments 
spaceOrLineComment :: Parser ()
spaceOrLineComment = space (void spaceChar) (skipLineComment "--") empty

lexeme :: Parser a -> Parser a
lexeme p = p <* horizontalSpace

lInteger :: Parser Integer
lInteger = lexeme $ signed horizontalSpace decimal

keywords :: [String]
keywords =
  [ "let",
    "in",
    "case",
    "of"
  ]

possibleIdentifierChar :: Parser Char
possibleIdentifierChar = satisfy (\c -> isAlphaNum c || c == '_' || c == '\'')

lIdentifier :: Parser Identifier
lIdentifier = lexeme $ try $ do
  c <- satisfy isAlpha
  cs <- many possibleIdentifierChar
  let name = c : cs
  if name `elem` keywords
    then fail $ "reserved keyword used as name: " ++ name
    else return name

-- Currently not used, but could be useful in the future.
-- lString :: Parser String
-- lString = lexeme $ try $ do
--   c <- satisfy isAlpha
--   cs <- many possibleIdentifierChar
--   pure (c : cs)

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy possibleIdentifierChar

lSymbol :: String -> Parser ()
lSymbol s = lexeme $ void $ try (chunk s)

-- | Single colon for list cons / pattern cons, not part of @::@.
lColonCons :: Parser ()
lColonCons = lexeme $ lSymbol ":" <* notFollowedBy (satisfy (== ':'))

-- | Surface @()@ as @PEmptyType@ (patterns, expressions, application args).
pLeftEmptyType :: Parser (LeftExpr a)
pLeftEmptyType =
  PEmptyType <$ try (lSymbol "(" *> lSymbol ")")

-- ---------------------------------------------------------------------------
-- Types
--
-- Declaration types: bare type, @->@, or @<->@ with a single type (or tuple) on
-- each side.

pFunctionTypeExpr :: Parser FunctionTypeExpression
pFunctionTypeExpr = do
  lhs <- pTypeAtom
  choice
    [ TNonReversibleFunction lhs <$> (lSymbol "->" *> pTypeAtom),
      TReversibleFunction lhs <$> (lSymbol "<->" *> pTypeAtom),
      pure $ TNonReversibleFunctionNoArg lhs
    ]

pTypeAtom :: Parser TypeExpr
pTypeAtom = pTypeParens <|> pTypeAtomSimple

pTypeParens :: Parser TypeExpr
pTypeParens =
  try $
    do
      lSymbol "("
      choice
        [ TEmptyType <$ try (lSymbol ")"),
          do
            t <- pTypeAtomSimple
            rest <- many (try (lSymbol "," *> pTypeAtomSimple))
            lSymbol ")"
            case rest of
              [] -> pure (TParen t)
              _ -> pure (TTuple (t : rest))
        ]

pTypeAtomSimple :: Parser TypeExpr
pTypeAtomSimple = do
  t <- TConstructor <$> lIdentifier
  choice
    [ try $ do
        lSymbol "["
        choice
          [ TVec t <$> (lInteger <* lSymbol "]"),
            TPolymorphicVec t <$ lSymbol "]"
          ],
      pure t
    ]

-- ---------------------------------------------------------------------------
-- Patterns
-- Patterns and left expressions (no application on patterns)
-- Bracket lists [q0, q1] and cons patterns x:xs desugar to the same AST.
-- TODO: Clean up pattern/left expression/expression parser, as many functions are duplicated. 
pPattern :: Parser Pattern
pPattern = PLeftExpr <$> pPatLeftExpr

pPatLeftExpr :: Parser (LeftExpr Pattern)
pPatLeftExpr = pPatList <|> pPatCons

pPatList :: Parser (LeftExpr Pattern)
pPatList = do
  lSymbol "["
  choice
    [ PNil <$ lSymbol "]",
      do
        p <- pPatAtom
        rest <- many (lSymbol "," *> pPatAtom)
        lSymbol "]"
        pure $ listLeftExpr (p : rest)
    ]

pPatCons :: Parser (LeftExpr Pattern)
pPatCons = makeExprParser pPatAtom [[InfixR (PCons <$ lColonCons)]]

pPatAtom :: Parser (LeftExpr Pattern)
pPatAtom =
  choice
    [ pLeftEmptyType,
      PInteger <$> try lInteger,
      PVar <$> lIdentifier,
      pPatParens
    ]

-- | Parentheses on patterns: grouping is stripped; tuples desugar to @PTuple@.
pPatParens :: Parser (LeftExpr Pattern)
pPatParens =
  try $
    do
      lSymbol "("
      p <- pPatLeftExpr
      choice[ 
        do
          spaceOrLineComment
          lSymbol ")"
          pure p,
        do
          rest <- some (lSymbol "," *> pPatAsPattern)
          spaceOrLineComment
          lSymbol ")"
          pure (tupleLeftExpr (PLeftExpr p : rest)) 
        ]

-- | Pattern form used for tuple elements (@(x, y)@ arms).
pPatAsPattern :: Parser Pattern
pPatAsPattern = PLeftExpr <$> pPatLeftExpr

-- ---------------------------------------------------------------------------
-- Left-expression arguments (@LeftExpr Expr@) for application and list cells

pAppArg :: Parser (LeftExpr Expr)
pAppArg = pAppArgList <|> pAppArgAtom

pAppArgList :: Parser (LeftExpr Expr)
pAppArgList = do
  lSymbol "["
  choice
    [ PNil <$ lSymbol "]",
      do
        e <- pAppArgAtom
        rest <- many (lSymbol "," *> pAppArgAtom)
        lSymbol "]"
        pure $ listLeftExpr (e : rest)
    ]

pAppArgAtom :: Parser (LeftExpr Expr)
pAppArgAtom =
  choice
    [ pLeftEmptyType,
      PLit <$> try lInteger,
      PVar <$> lIdentifier,
      pAppArgParens
    ]

-- | Parenthesized application argument (e.g. @(qinit 2)@, @(I q1)@).
pAppArgParens :: Parser (LeftExpr Expr)
pAppArgParens =
  try $
    do
      lSymbol "("
      choice
        [ PEmptyType <$ try (spaceOrLineComment *> lSymbol ")"),
          do
            e <- pExpr
            spaceOrLineComment
            lSymbol ")"
            pure (PParen e)
        ]

-- | List / cons cell at expression level; may embed full @Expr@ via @PParen@.
pLeftExprElem :: Parser (LeftExpr Expr)
pLeftExprElem = pAppArgList <|> pLeftExprCons

pLeftExprCons :: Parser (LeftExpr Expr)
pLeftExprCons = makeExprParser pLeftExprAtom [[InfixR (PCons <$ lColonCons)]]

pLeftExprAtom :: Parser (LeftExpr Expr)
pLeftExprAtom =
  choice
    [ pLeftEmptyType,
      PLit <$> try lInteger,
      try pLeftExprApp,
      PVar <$> lIdentifier,
      pLeftExprParens
    ]

-- | Application inside a list cell, stored as @PParen (EApp ...)@.
pLeftExprApp :: Parser (LeftExpr Expr)
pLeftExprApp = do
  fn <- lIdentifier
  horizontalSpace
  arg <- pAppArg
  pure (PParen (EApp fn arg))

-- | Parenthesized list cell (e.g. @(I q1)@ inside @[0, meas (I q1)]@).
pLeftExprParens :: Parser (LeftExpr Expr)
pLeftExprParens =
  try $
    do
      lSymbol "("
      choice
        [ PEmptyType <$ try (spaceOrLineComment *> lSymbol ")"),
          do
            e <- pExpr
            spaceOrLineComment
            lSymbol ")"
            pure (PParen e)
        ]

-- ---------------------------------------------------------------------------
-- Expressions

pExpr :: Parser Expr
pExpr =
  choice
    [ pExprLet,
      pExprCase,
      pExprSimple
    ]

pExprLet :: Parser Expr
pExprLet =
  ELet <$> (lKeyword "let" *> pLetBindings) <*> (spaceOrLineComment *> lKeyword "in" *> pExpr)

pExprCase :: Parser Expr
pExprCase =
  ECase
    <$> (lKeyword "case" *> pExprSimple)
    <*> (lKeyword "of" *> spaceOrLineComment *> pCaseArms)

pExprSimple :: Parser Expr
pExprSimple = pExprList <|> pExprCons

pExprCons :: Parser Expr
pExprCons = makeExprParser pExprAtomic [[InfixR (leCons <$ lColonCons)]]
  where
    leCons e1 e2 = ELeftExpr (PCons (exprAsLeftExpr e1) (exprAsLeftExpr e2))

exprAsLeftExpr :: Expr -> LeftExpr Expr
exprAsLeftExpr (ELeftExpr le) = le
exprAsLeftExpr (EApp fn arg) = PParen (EApp fn arg)
exprAsLeftExpr e =
  error $
    "internal parser error: expected a left expression, got: "
      ++ show e

pExprList :: Parser Expr
pExprList =
  try (lSymbol "[" *> lSymbol "]" *> pure (listExpr []))
    <|> do
      lSymbol "["
      e <- pLeftExprElem
      rest <- many (lSymbol "," *> pLeftExprElem)
      lSymbol "]"
      pure (listExpr (e : rest))

-- | Atomic expression: apps, left values, grouped @case@/@let@, tuples, stripped parens.
pExprAtomic :: Parser Expr
pExprAtomic =
  choice
    [ ELeftExpr <$> pLeftEmptyType,
      pExprGrouped,
      pExprTupleInParens,
      pExprParens,
      pExprVarOrApp,
      pExprList,
      ELeftExpr . PLit <$> try lInteger
    ]

-- | @([0, 0], I q2')@ — expression-level tuple (elements are full @Expr@).
pExprTupleInParens :: Parser Expr
pExprTupleInParens =
  try $
    do
      lSymbol "("
      e <- pExprAtomic
      rest <- some (lSymbol "," *> pExprAtomic)
      spaceOrLineComment
      lSymbol ")"
      pure (tupleExpr (e : rest))

-- | @(...)@ around @case@ / @let@ — stored as @ELeftExpr (PParen ...)@.
pExprGrouped :: Parser Expr
pExprGrouped =
  try $
    do
      lSymbol "("
      e <- choice [pExprCase, pExprLet]
      spaceOrLineComment
      lSymbol ")"
      pure (ELeftExpr (PParen e))

-- | Other parentheses: grouping only, stripped (e.g. @(I q2')@, @(meas x : xs)@).
pExprParens :: Parser Expr
pExprParens =
  try $
    do
      lSymbol "("
      choice
        [ ELeftExpr PEmptyType <$ try (spaceOrLineComment *> lSymbol ")"),
          do
            notFollowedBy (choice [lKeyword "case", lKeyword "let"])
            e <- pExprSimple
            spaceOrLineComment
            lSymbol ")"
            pure e
        ]

pExprVarOrApp :: Parser Expr
pExprVarOrApp =
  choice
    [ try $ do
        fn <- lIdentifier
        horizontalSpace
        arg <- pAppArg
        pure (EApp fn arg),
      ELeftExpr . PVar <$> lIdentifier
    ]

pLetBindings :: Parser [(Pattern, Expr)]
pLetBindings =
  some $
    try $
      do
        spaceOrLineComment
        notFollowedBy (lKeyword "in")
        (,) <$> pPattern <*> (lSymbol "=" *> pExprSimple)

pCaseArms :: Parser [(Pattern, Expr)]
pCaseArms =
  some $
    try $
      do
        spaceOrLineComment
        (,) <$> pPattern <*> (lSymbol "->" *> spaceOrLineComment *> pExpr)

-- ---------------------------------------------------------------------------
-- Declarations and programs

pDecl :: Parser Decl
pDecl = do
  name <- lIdentifier
  lSymbol "::"
  ty <- pFunctionTypeExpr
  spaceOrLineComment
  clauses <- some (pFunClause name)
  pure $ Decl name ty clauses

pFunClause :: Identifier -> Parser FunClause
pFunClause name =
  try $
    do
      spaceOrLineComment
      n <- lIdentifier
      when (n /= name) $
        fail ("expected clause for " ++ name ++ " but got " ++ n)
      param <- pFunClauseParam
      lSymbol "="
      spaceOrLineComment
      rhs <- pExpr
      pure $ FunClause param rhs

pFunClauseParam :: Parser Pattern
pFunClauseParam =
  choice
    [ try (lookAhead (lSymbol "=")) >> pure PNoArg,
      pPattern
    ]

pProgram :: Parser Program
pProgram = Program <$> many (pDecl <* spaceOrLineComment)

parseTensorLang :: FilePath -> String -> Either String Program
parseTensorLang filename input =
  case parse (spaceOrLineComment *> pProgram <* eof) filename input of
    Left err -> Left (errorBundlePretty err)
    Right prog -> Right prog
