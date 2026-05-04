module Parser (parseTensorLang) where

import AST (Circuit(..), Program(..), GateName, Gate(..), Primitive(..))
import Control.Monad (void)
import Data.Char (isAlpha, isAlphaNum, isDigit)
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
import Text.Megaparsec.Char (space, newline, spaceChar)

type Parser = Parsec Void String

lexeme :: Parser a -> Parser a
lexeme p = p <* space

lInteger :: Parser Integer
lInteger =
  lexeme $ read <$> some (satisfy isDigit) <* notFollowedBy (satisfy isAlphaNum)


-- Vurder om jeg skal ha "∘", eller compose som ord/mulige ord i språket: Nei, bare i IR som blir brukt for optimalisering
keywords :: [String]
keywords =
  [ "gate", "with", "qubits", "I", "X", "Y", "Z", "H", "CNOT"
  ]

lIdentifier :: Parser GateName
lIdentifier = lexeme $ try $ do
  c <- satisfy isAlpha
  cs <- many $ satisfy isAlphaNum
  let name = c:cs
  -- reject primitive keywords
  if name `elem` keywords
    then fail $ "reserved keyword used as name: " ++ name
    else return name

lString :: String -> Parser ()
lString s = lexeme $ void $ chunk s

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy (satisfy isAlphaNum)



-- pCircuit :: Parser Circuit
-- pCircuit = 
--   choice[ 
--       I <$> (lKeyword "I" *> lInteger),
--       X <$> (lKeyword "X" *> lInteger),
--       Y <$> (lKeyword "Y" *> lInteger),
--       Z <$> (lKeyword "Z" *> lInteger),
--       H <$> (lKeyword "H" *> lInteger)
--     ]

-- Sjekk om jeg må ha en end char for å vite når en gate slutter, eller om jeg kan bare ha space og newline som separatorer.
-- Hvordan legge : som en del av språket?
-- Hvordan vil jeg at språket skal se ut? Mer Python, Haskell eller C aktig? 
-- pExp :: Parser Exp
-- pExp = Circuit <$> (lKeyword "gate with" *> lInteger <* lKeyword "qubits:") <*> pCircuit

-- parseTensorLang :: FilePath -> String -> Either String Exp
-- parseTensorLang fname s = case parse (space *> pExp <* eof) fname s of
--   Left err -> Left $ errorBundlePretty err
--   Right x -> Right x

-- -- Primitive gate parser (handles fixed names)
-- pPrimitive :: Parser Primitive
-- pPrimitive = do
--   name <- lexeme $ try (string "I"   <* notFollowedBy alphaNum) <|>
--                      try (string "X"   <* notFollowedBy alphaNum) <|>
--                      try (string "Y"   <* notFollowedBy alphaNum) <|>
--                      try (string "Z"   <* notFollowedBy alphaNum) <|>
--                      try (string "H"   <* notFollowedBy alphaNum) <|>
--                      try (string "CNOT" <* notFollowedBy alphaNum)
--   case name of
--     "I"    -> I    <$> lInteger
--     "X"    -> X    <$> lInteger
--     "Y"    -> Y    <$> lInteger
--     "Z"    -> Z    <$> lInteger
--     "H"    -> H    <$> lInteger
--     "CNOT" -> CNOT <$> lInteger <*> lInteger
--     _      -> fail "unknown primitive"

pPrimitive :: Parser Primitive
pPrimitive = choice
  [ I <$> (lKeyword "I" *> lInteger),
    X <$> (lKeyword "X" *> lInteger),
    Y <$> (lKeyword "Y" *> lInteger),
    Z <$> (lKeyword "Z" *> lInteger), 
    H <$> (lKeyword "H" *> lInteger),
    CNOT <$> (lKeyword "CNOT" *> lInteger) <*> lInteger  -- two arguments. Works like this because of the way Applicative parsing works: CNOT <$> p1 <*> p2 is like (CNOT <$> p1) <*> p2. <*> needs a wraped/parser of a function, and CNOT <$> p1 gives us a parser that produces a function waiting for the second argument. Then <*> p2 applies that function to the result of p2.
  ]



-- Parse a single gate: either primitive or call
pGate :: Parser Gate
pGate = choice
  [ Prim <$> pPrimitive, pCall]
  where
    pCall = do
      name <- lIdentifier
      args <- some lInteger   -- at least one argument
      return $ Call name args

-- Parse the body of a circuit (indented gates)
pCircuitBody :: Parser [Gate]
pCircuitBody = many $ do
  --void $ some spaceChar    -- require indentation. many would also accept 0 spaces
  gate <- pGate
  --void newline
  return gate

-- Parse a full circuit definition: "gate <name> with <n> qubits:"
pDefinition :: Parser (GateName, Circuit)
pDefinition = do
  lKeyword "gate"
  name <- lIdentifier
  lKeyword "with"
  n <- lInteger
  lKeyword "qubits"
  lString ":" --maybe optional if I want to allow both "gate G with 2 qubits:" and "gate G with 2 qubits"
  --void newline
  gates <- pCircuitBody
  return (name, Circuit { numQubits = n, gates = gates })

-- Parse a whole program (sequence of definitions)
pProgram :: Parser Program
pProgram = do
  defs <- many pDefinition
  pure $ Program defs

parseTensorLang :: FilePath -> String -> Either String Program
parseTensorLang filename input =
  case parse (space *> pProgram <* eof) filename input of
    Left err -> Left (errorBundlePretty err)
    Right prog -> Right prog