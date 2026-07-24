module Parser (parseTensorLang) where

import AST
  ( Decl (..),
    Expr (..),
    FunClause (..),
    FunctionTypeExpression (..),
    Identifier,
    LeftExpr (..),
    Pattern (..),
    PrimType (..),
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

-- ---------------------------------------------------------------------------
-- Types
--
-- Declaration types: bare type, @->@, or @<->@ with a single type (or tuple) on
-- each side. Parentheses around a single type are stripped; @()@ is not a type.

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
      t <- pTypeAtomSimple
      rest <- many (try (lSymbol "," *> pTypeAtomSimple))
      lSymbol ")"
      case rest of
        [] -> pure t
        _ -> pure (TTuple (t : rest))

pTypeAtomSimple :: Parser TypeExpr
pTypeAtomSimple = do
  name <- lIdentifier
  t <- case name of
    "Program" -> pure (TPrim TProgram)
    "Nat" -> pure (TPrim TNat)
    "Bit" -> pure (TPrim TBit)
    "Qubit" -> pure (TPrim TQubit)
    _ -> fail $ "unknown type: " ++ name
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

pPatLeftExpr :: Parser LeftExpr
pPatLeftExpr = pPatList <|> pPatCons

pPatList :: Parser LeftExpr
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

pPatCons :: Parser LeftExpr
pPatCons = makeExprParser pPatAtom [[InfixR (PCons <$ lColonCons)]]

pPatAtom :: Parser LeftExpr
pPatAtom =
  choice
    [ PLitUnresolved <$> try lInteger,
      PName <$> lIdentifier,
      pPatParens
    ]

-- | Parentheses on patterns: grouping is stripped; tuples desugar to @PTuple@.
pPatParens :: Parser LeftExpr
pPatParens =
  try $
    do
      lSymbol "("
      p <- pPatLeftExpr
      choice
        [ do
            spaceOrLineComment
            lSymbol ")"
            pure p,
          do
            rest <- some (lSymbol "," *> pPatLeftExpr)
            spaceOrLineComment
            lSymbol ")"
            pure (tupleLeftExpr (p : rest))
        ]

-- ---------------------------------------------------------------------------
-- Left-expression arguments for application and list cells

pAppArg :: Parser LeftExpr
pAppArg = pAppArgList <|> pAppArgAtom

pAppArgList :: Parser LeftExpr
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

pAppArgAtom :: Parser LeftExpr
pAppArgAtom =
  choice
    [ PLitUnresolved <$> try lInteger,
      PName <$> lIdentifier,
      pAppArgParens
    ]

-- | Parenthesized application argument (e.g. @(qinit 2)@, @(I q1)@).
pAppArgParens :: Parser LeftExpr
pAppArgParens =
  try $
    do
      lSymbol "("
      e <- pLeftExprElem
      spaceOrLineComment
      lSymbol ")"
      pure e

-- | List / cons cell at expression level.
pLeftExprElem :: Parser LeftExpr
pLeftExprElem = pAppArgList <|> pLeftExprCons

pLeftExprCons :: Parser LeftExpr
pLeftExprCons = makeExprParser pLeftExprAtom [[InfixR (PCons <$ lColonCons)]]

pLeftExprAtom :: Parser LeftExpr
pLeftExprAtom =
  choice
    [ PLitUnresolved <$> try lInteger,
      try pLeftExprApp,
      PName <$> lIdentifier,
      pLeftExprParens
    ]

-- | Application inside a list cell, e.g. @meas (I q1)@.
pLeftExprApp :: Parser LeftExpr
pLeftExprApp = do
  fn <- lIdentifier
  horizontalSpace
  arg <- pAppArg
  pure (PApply fn arg)

-- | Parenthesized list cell (e.g. @(I q1)@ inside @[0, meas (I q1)]@).
pLeftExprParens :: Parser LeftExpr
pLeftExprParens =
  try $
    do
      lSymbol "("
      e <- pLeftExprElem
      spaceOrLineComment
      lSymbol ")"
      pure e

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

exprAsLeftExpr :: Expr -> LeftExpr
exprAsLeftExpr (ELeftExpr le) = le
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
    [ pExprGrouped,
      pExprTupleInParens,
      pExprParens,
      pExprVarOrApp,
      pExprList,
      ELeftExpr . PLitUnresolved <$> try lInteger
    ]

-- | @([0, 0], I q2')@ — tuple elements are left-expressions.
pExprTupleInParens :: Parser Expr
pExprTupleInParens =
  try $
    do
      lSymbol "("
      e <- pLeftExprElem
      rest <- some (lSymbol "," *> pLeftExprElem)
      spaceOrLineComment
      lSymbol ")"
      pure (tupleExpr (e : rest))

-- | @(...)@ around @case@ / @let@ — parentheses stripped.
pExprGrouped :: Parser Expr
pExprGrouped =
  try $
    do
      lSymbol "("
      e <- choice [pExprCase, pExprLet]
      spaceOrLineComment
      lSymbol ")"
      pure e

-- | Other parentheses: grouping only, stripped (e.g. @(I q2')@, @(meas x : xs)@).
pExprParens :: Parser Expr
pExprParens =
  try $
    do
      lSymbol "("
      notFollowedBy (choice [lKeyword "case", lKeyword "let"])
      e <- pExprSimple
      spaceOrLineComment
      lSymbol ")"
      pure e

pExprVarOrApp :: Parser Expr
pExprVarOrApp =
  choice
    [ try $ do
        fn <- lIdentifier
        horizontalSpace
        arg <- pAppArg
        pure (ELeftExpr (PApply fn arg)),
      ELeftExpr . PName <$> lIdentifier
    ]

pLetBindings :: Parser [(LeftExpr, Expr)]
pLetBindings =
  some $
    try $
      do
        spaceOrLineComment
        notFollowedBy (lKeyword "in")
        (,) <$> pPatLeftExpr <*> (lSymbol "=" *> pExprSimple)

pCaseArms :: Parser [(LeftExpr, Expr)]
pCaseArms =
  some $
    try $
      do
        spaceOrLineComment
        (,) <$> pPatLeftExpr <*> (lSymbol "->" *> spaceOrLineComment *> pExpr)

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
