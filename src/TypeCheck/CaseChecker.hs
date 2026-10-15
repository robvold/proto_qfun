module TypeCheck.CaseChecker (
  checkDeclExhaustive,
  checkPatternExhaustive,
) where

import qualified TypedAST as T
import TypeCheck.Error (TypeError (..))
import TypeCheck.Monad (TC, throwTC)
import Data.List (nub)
import Types (Bit (..))
import Control.Monad (when)


--------------------------------------------------------------------------------
-- Exhaustive and orthogonality checking of patterns
--------------------------------------------------------------------------------

-- TODO: Look into this
-- Question: Should this be allowed?
-- Looks more like RFun, with a first match policy.
-- f :: Bit[2] <-> Bit[2]
-- f [0,0] = [0,1]
-- f [0,1] = [0,0]
-- f b = b
-- This could compile down to "DirectSum X Id", so it could be considerd a valid function.
-- I will not allow this for now, but we could allow it in the future!
-- Write about this in the report, and argue that I don't want any hidden behavior.

-- Should this also typecheck? 
-- It only flips the first bit and keeps the rest of the array unchanged.
-- f :: Bit[2] <-> Bit[2]
-- f 0: qs = 1 : qs
-- f 1: qs = 0 : qs

-- This should typecheck
-- f :: Bit[4] <-> Bit[4]
-- f 0 : b1 : bs = 0 : b1 : bs
-- f 1 : b1 : bs = 1 : (not b1) : bs

-- f :: Bit[4] <-> Bit[4]
-- f 0 : bs = 1 : bs
-- f 1 : bs = 0 : bs


-- potetial annen algo:
-- Check pattern element vis, leg dette i en ny liste og sjekk at alle elementene er unike.


-- TODO: Rename function to a more descriptive name
checkDeclExhaustive :: T.Decl -> TC ()
checkDeclExhaustive decl =
  checkPatternExhaustive inType patternList
  where
    patternList = map T.clauseParams (T.declClauses decl)
    inType = inputType (T.declType decl)

-- Input type of a -> or <-> declaration. Nullary decls have none.
inputType :: T.FunctionTypeExpression -> Maybe T.TypeExpr
inputType (T.TReversibleFunction t _) = Just t
inputType (T.TNonReversibleFunction t _) = Just t
inputType (T.TNonReversibleFunctionNoArg _) = Nothing

-- Total classical bits. Qubits and other fields contribute nothing.
bitWidth :: T.TypeExpr -> Maybe Integer
bitWidth t = if bitCount t == 0 then Nothing else Just (bitCount t)

bitCount :: T.TypeExpr -> Integer
bitCount (T.TPrim T.TBit) = 1
bitCount (T.TVec (T.TPrim T.TBit) n) = n
bitCount (T.TTuple ts) = sum (map bitCount ts)
bitCount _ = 0

checkPatternExhaustive :: Maybe T.TypeExpr -> [T.Pattern] -> TC ()
checkPatternExhaustive mInput pats =
  case mInput of
    Just ty | Just k <- bitWidth ty -> 
        let mArms = traverse (bitArm ty) pats 
        in case mArms of
            Just arms -> checkBitArms k arms
            Nothing -> throwTC (InvalidPatternError "pattern is not a bit pattern")
    _ ->
      pure ()

checkBitArms :: Integer -> [BitPrefix] -> TC ()
checkBitArms bitWidthNum arms = do
  mapM_ (armSpan bitWidthNum) arms
  let covered = concatMap expand arms
      unique = nub covered
  when (length unique < length covered) $
    throwTC OverlappingArms
  when (bitWidthNum < 0 || fromIntegral (length unique) /= (2 ^ bitWidthNum :: Integer)) $
    throwTC InexhaustiveArms

-- The mask must be exactly the declared bit width.
armSpan :: Integer -> BitPrefix -> TC ()
armSpan bitWidthNum (BitPrefix slots)
  | fromIntegral (length slots) == bitWidthNum = pure ()
  | otherwise = throwTC (NotCorrectArmLengthError bitWidthNum (fromIntegral (length slots)))

-- Expands to a list of all possible completions of the wildcard holes.
-- This function becomes very slow for large bit widths.
expand :: BitPrefix -> [[Bool]]
expand (BitPrefix slots) =
  sequence (map choice slots)
  where
    choice Nothing = [False, True]
    choice (Just b) = [b]

-- Just b is a fixed bit. Nothing is a wildcard at that position.
data BitPrefix = BitPrefix [Maybe Bool]

bitArm :: T.TypeExpr -> T.Pattern -> Maybe BitPrefix
bitArm ty (T.PLeftExpr le) = bitSlots ty le
bitArm _ T.PNoArg = Nothing

-- Returns the slots from the pattern and the type of the expression.
bitSlots :: T.TypeExpr -> T.LeftExpr -> Maybe BitPrefix
bitSlots ty (T.PVar _) =
  Just (BitPrefix (replicate (fromIntegral (bitCount ty)) Nothing))
bitSlots (T.TPrim T.TBit) (T.PDataType (T.LitBit (Bit b))) =
  Just (BitPrefix [Just b])
bitSlots (T.TVec (T.TPrim T.TBit) n) le =
  vecSlots n le
bitSlots (T.TTuple ts) (T.PTuple es) -- TODO: Check that non-correct arity of tuple is caught before or after this.
  | length ts == length es =
      BitPrefix . concat <$> traverse (uncurry component) (zip ts es)
bitSlots ty _
  | bitCount ty == 0 = Just (BitPrefix [])
bitSlots _ _ = Nothing

component :: T.TypeExpr -> T.LeftExpr -> Maybe [Maybe Bool]
component ty le
  | bitCount ty == 0 = Just []
  | otherwise = do
      BitPrefix xs <- bitSlots ty le
      pure xs

-- Returns the slots given a list and its length.
vecSlots :: Integer -> T.LeftExpr -> Maybe BitPrefix
vecSlots _ T.PNil =
  Just (BitPrefix [])
vecSlots n (T.PVar _) =
  Just (BitPrefix (replicate (fromIntegral n) Nothing))
vecSlots _ (T.PDataType (T.LitBit (Bit b))) =
  Just (BitPrefix [Just b])
vecSlots n (T.PCons a b)
  | n > 0 = do
      h <- oneBit a
      BitPrefix rest <- vecSlots (n - 1) b
      Just (BitPrefix (h : rest))
      where 
        oneBit (T.PDataType (T.LitBit (Bit bit))) = Just (Just bit)
        oneBit (T.PVar _) = Just Nothing
        oneBit _ = Nothing
vecSlots _ _ = Nothing


