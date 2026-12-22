{-# LANGUAGE OverloadedStrings #-}

-- | Compare the value of an @#if@ expression with a second evaluator.
--
-- The standard input is the expression. The evaluator in this file obeys the
-- C standard and shares no code with the library. It gives no value to an
-- expression that C does not permit, and the target then accepts each result.
module Main (main) where

import Aihc.Cpp (Result (..), Step (..), defaultConfig, preprocess)
import Control.Monad (guard, unless)
import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Char8 as C
import Data.Char (digitToInt, isAlpha, isAscii, isDigit, isHexDigit, toLower)
import Data.List (find, isPrefixOf)
import Data.Maybe (fromMaybe)

main :: IO ()
main = do
  source <- map (\c -> if c == '\n' then ' ' else c) . C.unpack <$> C.getContents
  case tokenize source of
    Just tokens
      | Just expected <- evaluate tokens,
        library source /= expected ->
          errorWithoutStackTrace ("wrong branch: " <> reason expected tokens)
    _ -> pure ()

-- | Does the library select the first branch?
library :: String -> Bool
library expression =
  case preprocess defaultConfig (C.pack (prologue <> "#if " <> expression <> "\nYES\n#else\nNO\n#endif\n")) of
    Done result -> "YES" `C.isInfixOf` resultOutput result
    NeedInclude _ _ -> error "the expression made an include"

-- | The macros here have the same meaning in 'atom'.
prologue :: String
prologue =
  unlines
    [ "#define ONE 1",
      "#define ZERO 0",
      "#define NEG (-3)",
      "#define MIN_VERSION_base(a,b,c) ((a)<4||(a)==4&&(b)<18||(a)==4&&(b)==18&&(c)<=2)"
    ]

-- | Why the library is wrong. Each reason is a different failure for the
-- fuzzer.
reason :: Bool -> [Token] -> String
reason expected tokens
  | library (unwords (map spelling tokens)) == expected = "adjacent operators"
  | Just token <- find (`elem` rare) (map spelling tokens) = "operator " <> token
  | any isHexadecimal tokens = "hexadecimal number"
  | any hasSuffix tokens = "number suffix"
  | any isOctal tokens = "octal number"
  | hasUnaryPlus (Punctuation "(" : tokens) = "unary +"
  | any ((`elem` ["/", "%"]) . spelling) tokens = "division"
  | otherwise = "other"
  where
    rare = ["?", "&", "|", "^", "~", "<<", ">>"]
    isHexadecimal token = "0x" `isPrefixOf` map toLower (number token)
    hasSuffix = not . all isDigit . number
    isOctal token = length (number token) > 1 && "0" `isPrefixOf` number token
    number (Number text _) = text
    number _ = ""
    hasUnaryPlus (Punctuation before : rest@(Punctuation "+" : _)) = before /= ")" || hasUnaryPlus rest
    hasUnaryPlus (_ : rest) = hasUnaryPlus rest
    hasUnaryPlus [] = False

data Token = Number String Integer | Name String | Punctuation String
  deriving (Eq)

spelling :: Token -> String
spelling (Number text _) = text
spelling (Name text) = text
spelling (Punctuation text) = text

tokenize :: String -> Maybe [Token]
tokenize [] = Just []
tokenize text@(c : rest)
  | c `elem` (" \t" :: String) = tokenize rest
  | isNameStart c =
      let (name, after) = span isNameCharacter text
       in (Name name :) <$> tokenize after
  | isDigit c = do
      let (number, after) = span isNameCharacter text
      value <- numberValue (map toLower number)
      (Number number value :) <$> tokenize after
  -- A comment is not part of the expression.
  | any (`isPrefixOf` text) ["/*", "//", "--", "++"] = Nothing
  | otherwise = do
      operator <- find (`isPrefixOf` text) operators
      (Punctuation operator :) <$> tokenize (drop (length operator) text)
  where
    isNameStart x = isAscii x && isAlpha x || x == '_'
    isNameCharacter x = isNameStart x || isDigit x
    operators =
      ["||", "&&", "==", "!=", "<=", ">=", "<<", ">>"]
        <> map pure "()!~-+*/%<>&|^?:,"

-- | An unsigned number changes the type of the full expression, so do not
-- accept it.
numberValue :: String -> Maybe Integer
numberValue text = do
  guard (suffix `elem` ["", "l", "ll"] && not (null digits) && all valid digits)
  let value = foldl (\acc d -> acc * base + toInteger (digitToInt d)) 0 digits
  value <$ guard (inRange value)
  where
    (base, body) = case text of
      '0' : 'x' : rest -> (16, rest)
      '0' : rest@(_ : _) | all (`notElem` ("l" :: String)) (take 1 rest) -> (8, rest)
      _ -> (10, text)
    (digits, suffix) = span (\c -> if base == 16 then isHexDigit c else isDigit c) body
    valid c = toInteger (digitToInt c) < base

-- | Smaller than the range of @intmax_t@, so that no result depends on an
-- overflow.
inRange :: Integer -> Bool
inRange value = abs value < 2 ^ (62 :: Int)

-- | A value, or Nothing when the evaluation is an error. C permits an error
-- in an operand that it does not evaluate.
type Value = Maybe Integer

type Parser = [Token] -> Maybe (Value, [Token])

evaluate :: [Token] -> Maybe Bool
evaluate tokens = do
  (value, rest) <- conditional tokens
  unless (null rest) Nothing
  (/= 0) <$> value

conditional :: Parser
conditional tokens = do
  (condition, rest) <- binary precedence tokens
  case rest of
    Punctuation "?" : afterQuestion -> do
      (yes, afterYes) <- conditional afterQuestion
      afterColon <- expect ":" afterYes
      (no, afterNo) <- conditional afterColon
      Just (condition >>= \c -> if c /= 0 then yes else no, afterNo)
    _ -> Just (condition, rest)

-- | The binary operators, with the weakest first.
precedence :: [[String]]
precedence =
  [["||"], ["&&"], ["|"], ["^"], ["&"], ["==", "!="], ["<", ">", "<=", ">="], ["<<", ">>"], ["+", "-"], ["*", "/", "%"]]

binary :: [[String]] -> Parser
binary [] tokens = unary tokens
binary (level : tighter) tokens = binary tighter tokens >>= uncurry loop
  where
    loop left (Punctuation operator : rest)
      | operator `elem` level = do
          (right, rest') <- binary tighter rest
          loop (apply operator left right) rest'
    loop left rest = Just (left, rest)

apply :: String -> Value -> Value -> Value
apply "||" left right = left >>= \a -> if a /= 0 then Just 1 else truth . (/= 0) <$> right
apply "&&" left right = left >>= \a -> if a == 0 then Just 0 else truth . (/= 0) <$> right
apply operator left right = do
  a <- left
  b <- right
  value <- case operator of
    "|" -> Just (a .|. b)
    "^" -> Just (a `xor` b)
    "&" -> Just (a .&. b)
    "==" -> Just (truth (a == b))
    "!=" -> Just (truth (a /= b))
    "<" -> Just (truth (a < b))
    ">" -> Just (truth (a > b))
    "<=" -> Just (truth (a <= b))
    ">=" -> Just (truth (a >= b))
    "<<" -> shift shiftL a b
    ">>" -> shift shiftR a b
    "+" -> Just (a + b)
    "-" -> Just (a - b)
    "*" -> Just (a * b)
    "/" -> a `quot` b <$ guard (b /= 0)
    "%" -> a `rem` b <$ guard (b /= 0)
    _ -> Nothing
  value <$ guard (inRange value)
  where
    shift f a b = f a (fromInteger b) <$ guard (a >= 0 && b >= 0 && b < 62)

truth :: Bool -> Integer
truth b = if b then 1 else 0

unary :: Parser
unary (Punctuation operator : rest)
  | Just f <- lookup operator functions = do
      (value, rest') <- unary rest
      Just (f <$> value, rest')
  where
    functions = [("!", truth . (== 0)), ("-", negate), ("+", id), ("~", complement)]
unary tokens = atom tokens

atom :: Parser
atom (Number _ value : rest) = Just (Just value, rest)
atom (Punctuation "(" : rest) = do
  (value, rest') <- conditional rest
  (,) value <$> expect ")" rest'
atom (Name "defined" : Punctuation "(" : Name name : rest) = (,) (isDefined name) <$> expect ")" rest
atom (Name "defined" : Name name : rest) = Just (isDefined name, rest)
atom (Name "defined" : _) = Nothing
atom (Name "MIN_VERSION_base" : Punctuation "(" : rest) = do
  (a, afterA) <- conditional rest
  (b, afterB) <- expect "," afterA >>= conditional
  (c, afterC) <- expect "," afterB >>= conditional
  let atLeast x y z = truth ((x, y, z) <= (4, 18, 2))
  (,) (atLeast <$> a <*> b <*> c) <$> expect ")" afterC
-- C does not permit this name without its arguments. The others are names
-- that the library also defines, but not as numbers.
atom (Name name : rest)
  | name `elem` ["MIN_VERSION_base", "__FILE__", "__LINE__", "__DATE__", "__TIME__"] = Nothing
  | otherwise = Just (Just (fromMaybe 0 (lookup name objects)), rest)
  where
    objects = [("ONE", 1), ("ZERO", 0), ("NEG", -3)]
atom _ = Nothing

isDefined :: String -> Value
isDefined name
  | "__" `isPrefixOf` name = Nothing
  | otherwise = Just (truth (name `elem` ["ONE", "ZERO", "NEG", "MIN_VERSION_base"]))

expect :: String -> [Token] -> Maybe [Token]
expect text (Punctuation found : rest) | text == found = Just rest
expect _ _ = Nothing
