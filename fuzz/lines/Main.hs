{-# LANGUAGE OverloadedStrings #-}

-- | Make sure that the output lines stay in step with the input lines.
--
-- GHC reports source positions from those lines, and GNU @cpp -traditional@
-- keeps them in step. This target is not a part of @fuzz-preprocess@, because
-- the fuzzer does not mutate an input that fails.
module Main (main) where

import Aihc.Cpp (Result (..), Step (..), defaultConfig, preprocess)
import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C
import Data.Char (isAlpha, isDigit)

main :: IO ()
main = do
  source <- C.getContents
  when (hasPlainLineNumbers source && drifts source) $
    errorWithoutStackTrace ("line drift: " <> culprit source)

-- | Without these directives, the last line of the output has the number of the
-- last line of the source.
hasPlainLineNumbers :: ByteString -> Bool
hasPlainLineNumbers = not . any (changesLines . directiveName) . C.lines
  where
    changesLines name =
      name `elem` ["include", "error", "line"] || C.any isDigit (C.take 1 name)

-- | The word after the @#@ of a directive, or an empty string.
directiveName :: ByteString -> ByteString
directiveName line =
  case C.uncons (C.dropWhile isBlank line) of
    Just ('#', rest) -> C.takeWhile (\c -> isAlpha c || isDigit c) (C.dropWhile isBlank rest)
    _ -> ""
  where
    isBlank c = c `elem` (" \t\r\f\v" :: String)

-- | Tell if the line after the output has a different number from the line
-- after the source. The output starts with a @#line@, and has another one after
-- a macro call that makes too many lines.
drifts :: ByteString -> Bool
drifts source =
  foldl next 1 (C.lines (output (preprocess defaultConfig source))) /= length (C.lines source) + 1
  where
    next :: Int -> ByteString -> Int
    next number line =
      case C.stripPrefix "#line " line >>= C.readInt of
        Just (given, _) -> given
        Nothing -> number + 1

    output (Done result) = resultOutput result
    output (NeedInclude _ continue) = output (continue Nothing)

-- | The kind of the line that first moves the output. Each kind is a
-- different failure for the fuzzer.
culprit :: ByteString -> String
culprit source =
  case [prefix | n <- [1 .. length ls], let prefix = take n ls, drifts (C.unlines prefix)] of
    prefix : _ -> describe (reverse prefix)
    [] -> "end of input"
  where
    ls = C.lines source
    describe (line : before : _)
      | "\\" `C.isSuffixOf` before = "backslash before " <> kind line
    describe (line : _) = kind line
    describe [] = "empty input"
    kind line
      | name `elem` ["define", "undef", "if", "ifdef", "ifndef", "elif", "else", "endif", "pragma", "warning"] = "#" <> C.unpack name
      | C.null name = "text"
      | otherwise = "unknown directive"
      where
        name = directiveName line
