{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Cpp.Haskell
-- Description : Prepare Haskell source for CPP the way GHC and Cabal do
-- License     : Unlicense
--
-- GHC does more than run the C preprocessor on a Haskell module. It first
-- removes the literate markup of a @.lhs@ file, and it defines a set of
-- macros: the GHC version macros, the @-D@ and @-U@ flags from
-- @cpp-options@, and the @MIN_VERSION_\<package\>@ macros that Cabal writes
-- to @cabal_macros.h@. This module gives these steps, so that tools that
-- preprocess Haskell modules without GHC and Cabal see the same input.
--
-- All functions work on bytes, as 'Aihc.Cpp.preprocess' does. They do not
-- decode the source.
--
-- A typical pipeline is:
--
-- > let source' = injectMinVersionMacros options (minVersionMacroNames deps) (prepareSource file source)
-- >     cfg = defaultConfig {configInputFile = file, configMacros = macrosFromOptions options}
-- >  in preprocess cfg source'
module Aihc.Cpp.Haskell
  ( -- * Source preparation
    prepareSource,
    stripByteOrderMark,
    unliterate,

    -- * Macros
    ghcMacros,
    macrosFromOptions,
    minVersionMacroNames,
    injectMinVersionMacros,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import Data.Char (toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import System.FilePath (takeExtension)

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import qualified Data.ByteString.Char8 as C
-- >>> import qualified Data.Map.Strict as M
-- >>> import qualified Data.Set as S

-- | Prepare a module for the preprocessor: remove a leading UTF-8 byte
-- order mark and, for a @.lhs@ file, remove the literate markup.
--
-- >>> prepareSource "A.lhs" "\xEF\xBB\xBF> main = pure ()\n"
-- "  main = pure ()\n"
-- >>> prepareSource "A.hs" "> main = pure ()\n"
-- "> main = pure ()\n"
prepareSource :: FilePath -> ByteString -> ByteString
prepareSource inputFile source =
  let source' = stripByteOrderMark source
   in if map toLower (takeExtension inputFile) == ".lhs"
        then unliterate source'
        else source'

-- | Remove a leading UTF-8 byte order mark.
--
-- >>> stripByteOrderMark "\xEF\xBB\xBFx = 1\n"
-- "x = 1\n"
stripByteOrderMark :: ByteString -> ByteString
stripByteOrderMark source =
  fromMaybe source (BS.stripPrefix "\xEF\xBB\xBF" source)

-- | Remove literate Haskell markup, as GHC's @unlit@ step does.
--
-- If a line is @\\begin{code}@, the source uses LaTeX style: only the lines
-- between @\\begin{code}@ and @\\end{code}@ are code. Otherwise the source
-- uses bird tracks: only the lines that start with @>@ are code.
--
-- Each line that is not code becomes an empty line, so line numbers do not
-- change. In a bird-track line, a space replaces the @>@. This keeps each
-- column the same, which is necessary for layout when the code has tabs.
--
-- >>> C.putStr (unliterate "Text\n> main = pure ()\n")
-- <BLANKLINE>
--   main = pure ()
-- >>> C.putStr (unliterate "Text\n\\begin{code}\nmain = pure ()\n\\end{code}\n")
-- <BLANKLINE>
-- <BLANKLINE>
-- main = pure ()
-- <BLANKLINE>
unliterate :: ByteString -> ByteString
unliterate source
  | any (isMarker "\\begin{code}") sourceLines = C.unlines (latex False sourceLines)
  | otherwise = C.unlines (map birdLine sourceLines)
  where
    sourceLines = C.lines source

    birdLine line =
      case C.uncons line of
        Just ('>', rest) -> C.cons ' ' rest
        _ -> BS.empty

    latex _ [] = []
    latex inCode (line : rest)
      | isMarker "\\begin{code}" line = BS.empty : latex True rest
      | isMarker "\\end{code}" line = BS.empty : latex False rest
      | inCode = line : latex inCode rest
      | otherwise = BS.empty : latex inCode rest

    isMarker marker line = stripAsciiSpace line == marker

-- | The GHC version and size macros that GHC defines when it runs the C
-- preprocessor. The values are those of GHC 9.6.7 on a 64-bit target.
ghcMacros :: Map ByteString ByteString
ghcMacros =
  M.fromList
    [ ("__GLASGOW_HASKELL__", "906"),
      ("__GLASGOW_HASKELL_FULL_VERSION__", "\"9.6.7\""),
      ("__GLASGOW_HASKELL_PATCHLEVEL1__", "7"),
      ("__GLASGOW_HASKELL_PATCHLEVEL2__", "0"),
      ("WORD_SIZE_IN_BITS", "64"),
      ("WORD_SIZE_IN_BITS_FLOAT", "64.0"),
      ("SIZEOF_HSWORD", "8"),
      ("SIZEOF_HSDOUBLE", "8"),
      ("SIZEOF_HSFLOAT", "4")
    ]

-- | Make the macro table for 'Aihc.Cpp.configMacros' from a list of
-- @cpp-options@. The table starts as 'ghcMacros'. Each @-DNAME@,
-- @-DNAME=VALUE@ and @-UNAME@ option then adds or removes a macro, in
-- order. The function ignores all other options.
--
-- >>> M.lookup "DEBUG" (macrosFromOptions ["-DDEBUG"])
-- Just "1"
-- >>> M.lookup "LEVEL" (macrosFromOptions ["-DLEVEL=3"])
-- Just "3"
-- >>> M.member "__GLASGOW_HASKELL__" (macrosFromOptions ["-U__GLASGOW_HASKELL__"])
-- False
macrosFromOptions :: [String] -> Map ByteString ByteString
macrosFromOptions options =
  foldl apply ghcMacros (mapMaybe parseMacroOption options)
  where
    apply macros option =
      case option of
        Define name value -> M.insert name value macros
        Undefine name -> M.delete name macros

-- | The names of the @MIN_VERSION_\<package\>@ macros for a list of
-- package names. Cabal writes these macros for each dependency of a
-- component. A @-@ in a package name becomes @_@.
--
-- >>> minVersionMacroNames ["base", "unordered-containers"]
-- fromList ["MIN_VERSION_base","MIN_VERSION_unordered_containers"]
minVersionMacroNames :: [ByteString] -> Set ByteString
minVersionMacroNames = S.fromList . map macroName
  where
    macroName package = "MIN_VERSION_" <> C.map sanitize package
    sanitize '-' = '_'
    sanitize c = c

-- | Put a @#define@ line before the source for each @MIN_VERSION_*@ macro.
-- Each macro is true for all versions. The macros are
-- @MIN_VERSION_ghc@, @MIN_VERSION_GLASGOW_HASKELL@ and the given names.
-- A macro that an option in the list defines or undefines is not added.
--
-- Thus a module that has @#if MIN_VERSION_base(4,18,0)@ preprocesses
-- without the @cabal_macros.h@ file of Cabal.
--
-- >>> C.putStr (injectMinVersionMacros ["-UMIN_VERSION_GLASGOW_HASKELL"] (S.fromList ["MIN_VERSION_base"]) "x = 1\n")
-- #define MIN_VERSION_ghc(major1,major2,minor) 1
-- #define MIN_VERSION_base(major1,major2,minor) 1
-- x = 1
injectMinVersionMacros :: [String] -> Set ByteString -> ByteString -> ByteString
injectMinVersionMacros options names source =
  case compilerLines <> packageLines of
    [] -> source
    header -> C.unlines header <> source
  where
    fromOptions = S.fromList (map optionName (mapMaybe parseMacroOption options))
    compilerNames = S.fromList ["MIN_VERSION_ghc", "MIN_VERSION_GLASGOW_HASKELL"]
    shouldDefine name = not (name `S.member` fromOptions)
    compilerLines =
      [ "#define MIN_VERSION_ghc(major1,major2,minor) 1"
      | shouldDefine "MIN_VERSION_ghc"
      ]
        <> [ "#define MIN_VERSION_GLASGOW_HASKELL(ma,mi,pl1,pl2) 1"
           | shouldDefine "MIN_VERSION_GLASGOW_HASKELL"
           ]
    packageLines =
      [ "#define " <> name <> "(major1,major2,minor) 1"
      | name <- S.toAscList names,
        not (name `S.member` compilerNames),
        shouldDefine name
      ]

data MacroOption
  = Define ByteString ByteString
  | Undefine ByteString

optionName :: MacroOption -> ByteString
optionName (Define name _) = name
optionName (Undefine name) = name

parseMacroOption :: String -> Maybe MacroOption
parseMacroOption raw =
  case BS.stripPrefix "-D" option of
    Just rest ->
      let (name, value) = C.break (== '=') rest
       in if validName name
            then Just (Define name (if BS.null value then "1" else BS.drop 1 value))
            else Nothing
    Nothing ->
      case BS.stripPrefix "-U" option of
        Just name | validName name -> Just (Undefine name)
        _ -> Nothing
  where
    option = stripAsciiSpace (stripQuotes (C.pack raw))
    validName = not . BS.null . stripAsciiSpace

stripQuotes :: ByteString -> ByteString
stripQuotes bytes
  | BS.length bytes >= 2 && C.head bytes == '"' && C.last bytes == '"' =
      BS.init (BS.tail bytes)
  | otherwise = bytes

-- | Remove ASCII white space at the two ends. Only ASCII, so that a byte
-- of a multi-byte character is never removed.
stripAsciiSpace :: ByteString -> ByteString
stripAsciiSpace = C.dropWhileEnd isAsciiSpace . C.dropWhile isAsciiSpace
  where
    isAsciiSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\f' || c == '\v'
