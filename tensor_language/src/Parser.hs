module Parser (parseTensorLang) where

import AST
  ( Decl (..),
    Expr (..),
    FunClause (..),
    Identifier,
    Pattern (..),
    Program (..),
    TypeExpr (..),
    listExpr,
    listPattern,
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

lString :: Parser String
lString = lexeme $ try $ do
  c <- satisfy isAlpha
  cs <- many possibleIdentifierChar
  pure (c : cs)

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy possibleIdentifierChar

lSymbol :: String -> Parser ()
lSymbol s = lexeme $ void $ try (chunk s)

-- | Single colon for list cons / pattern cons, not part of @::@.
lColonCons :: Parser ()
lColonCons = lexeme $ lSymbol ":" <* notFollowedBy (satisfy (== ':'))

-- ---------------------------------------------------------------------------
-- Types

pTypeExpr :: Parser TypeExpr
pTypeExpr = do
  lhs <- pTypeAtom
  choice
    [ TNonReversibleFunction lhs <$> (lSymbol "->" *> pTypeAtom),
      TReversibleFunction lhs <$> (lSymbol "<->" *> pTypeAtom),
      pure lhs -- Parsing for main :: Program
    ]

pTypeAtom :: Parser TypeExpr
pTypeAtom = do
  t <- pTypeAtomSimple
  ts <- many (try (lSymbol "," *> pTypeAtomSimple))
  pure $ case ts of
    [] -> t
    _  -> TMultiArg (t : ts)

pTypeAtomSimple :: Parser TypeExpr
pTypeAtomSimple =
  choice
    [ TEmptyType <$ try (lSymbol "(" *> lSymbol ")"),
      TParen <$> (lSymbol "(" *> pTypeExpr <* lSymbol ")"),
      pTypeBrackets,
      TConstructor <$> lIdentifier
    ]

pTypeBrackets :: Parser TypeExpr
pTypeBrackets = do
  lSymbol "["
  t <- pTypeAtomSimple
  lSymbol ","
  choice
    [ TVec t <$> (lInteger <* lSymbol "]"),
      TPolymorphicVec t <$> (lString <* lSymbol "]")
    ]

-- ---------------------------------------------------------------------------
-- Patterns
--
-- Bracket lists [q0, q1] and cons patterns x:xs desugar to the same AST.

pPattern :: Parser Pattern
pPattern = pPatList <|> pPatCons

pPatList :: Parser Pattern
pPatList = do
  lSymbol "["
  choice
    [ PNil <$ lSymbol "]",
      do
        p <- pPatternAtom
        rest <- many (lSymbol "," *> pPatternAtom)
        lSymbol "]"
        pure $ listPattern (p : rest)
    ]

-- Right associative cons pattern: (x:y:zs) = x:(y:zs)
pPatCons :: Parser Pattern
pPatCons = makeExprParser pPatternAtom [[InfixR (PCons <$ lColonCons)]] -- makeExprParser expects a list of lists.

-- Atoms allowed in a cons chain, or inside a bracket list
pPatternAtom :: Parser Pattern
pPatternAtom =
  choice
    [ PInteger <$> try lInteger,
      PVar <$> lIdentifier,
      lSymbol "(" *> pPattern <* lSymbol ")"
    ]


-- ---------------------------------------------------------------------------
-- Expressions
--
-- @let@ / @case@ parse the whole expression (RFun-style), not as application
-- atoms. Bracket lists and @:@ cons chains sit below that layer.

-- | Full expression: @let@, @case@, or a simple expression.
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

-- | Expressions without a leading @let@ or @case@ (apps, cons, lists, etc.).
pExprSimple :: Parser Expr
pExprSimple = pExprList <|> pExprCons

pExprCons :: Parser Expr
pExprCons = makeExprParser pExprApp [[InfixR (ECons <$ lColonCons)]]

pExprApp :: Parser Expr
pExprApp =
  choice
    [ try $ do
        fn <- lIdentifier
        args <- many pExprAtom
        case args of
          [] -> pure $ EVar fn
          _  -> pure $ EApp fn args,
      pExprAtomNoList
    ]

-- Atoms in a cons chain or application (not bracket-list literals).
pExprAtomNoList :: Parser Expr
pExprAtomNoList =
  choice
    [ ELit <$> try lInteger,
      EParen <$> (lSymbol "(" *> pExpr <* lSymbol ")"),
      EVar <$> lIdentifier
    ]

pExprAtom :: Parser Expr
pExprAtom = pExprAtomNoList <|> pExprList

-- One slot inside @[ ... ]@.
pExprElem :: Parser Expr
pExprElem =
  choice
    [ try $ do
        fn <- lIdentifier
        args <- many pExprElemAtom
        case args of
          [] -> pure $ EVar fn
          _  -> pure $ EApp fn args,
      pExprElemAtom
    ]

pExprElemAtom :: Parser Expr
pExprElemAtom =
  choice
    [ ELit <$> try lInteger,
      EParen <$> (lSymbol "(" *> pExpr <* lSymbol ")"),
      EVar <$> lIdentifier
    ]

pExprList :: Parser Expr
pExprList =
  try (lSymbol "[" *> lSymbol "]" *> pure ENil)
    <|> do
      lSymbol "["
      e <- pExprElem
      rest <- many (lSymbol "," *> pExprElem)
      lSymbol "]"
      pure $ listExpr (e : rest)

pLetBindings :: Parser [(Pattern, Expr)]
pLetBindings =
  some $
    try $
      do
        spaceOrLineComment
        notFollowedBy (try $ chunk "in" <* notFollowedBy possibleIdentifierChar)
        (,) <$> pPattern <*> (lSymbol "=" *> spaceOrLineComment *> pExprSimple)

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
  ty <- pTypeExpr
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
      ps <- many pPattern
      lSymbol "="
      spaceOrLineComment
      rhs <- pExpr
      pure $ FunClause ps rhs

pProgram :: Parser Program
pProgram = Program <$> many (pDecl <* spaceOrLineComment)

parseTensorLang :: FilePath -> String -> Either String Program
parseTensorLang filename input =
  case parse (spaceOrLineComment *> pProgram <* eof) filename input of
    Left err -> Left (errorBundlePretty err)
    Right prog -> Right prog
