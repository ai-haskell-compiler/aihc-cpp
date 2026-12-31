{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Cpp (Config (..), Diagnostic (..), Result (..), Severity (..), Step (..), defaultConfig, preprocess)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import qualified Data.Map.Strict as M
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Test.Progress (CaseMeta (..), Outcome (..), evaluateCase, loadManifest)
import Test.Tasty (TestTree, defaultMain, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase)
import qualified Test.Tasty.QuickCheck as QC

main :: IO ()
main = do
  cases <- loadManifest
  checks <- mapM mkCase cases
  defaultMain
    ( testGroup
        "cpp-oracle"
        ( checks
            <> [linePragmaTest, dateTimeTest, functionMacroArgumentTest, functionMacroUnclosedCallTest, emptyParameterListTests, unclosedCallTimeTests, definedConditionSpacingTest, conditionExpressionTests, stringContinuationTests, tokenPastingTests, ccallLineCommentTest, outputLineTests]
            <> [pragmaOnceTest, macroRescanTests, pragmaInsideBlockCommentTests, encodingTests]
            <> [lineSpanTests]
            <> [QC.testProperty "dummy quickcheck property" prop_dummy]
        )
    )

-- | The preprocessor must be agnostic to the source encoding: bytes it
-- did not generate itself are copied through verbatim, whatever they
-- encode. GHC itself accepts an undecodable byte inside a comment (it
-- only rejects one where a token must be lexed), so rejecting such a
-- file outright would fail modules that really do compile.
encodingTests :: TestTree
encodingTests =
  testGroup
    "source encoding"
    [ testCase "latin-1 byte in a comment survives byte-for-byte" $ do
        -- The Stackage module that first exposed this: Ebnf2ps's
        -- Defaults.hs is ISO-8859-1 and has 0xA9 ((c)) in a comment.
        let input = "{-# LANGUAGE CPP #-}\n-- " <> byte 0xA9 <> " 2026\n#define X 1\nx = X\n"
            cfg = defaultConfig {configInputFile = "Defaults.hs"}
        preprocessTo cfg input
          @?= ("#line 1 \"Defaults.hs\"\n{-# LANGUAGE CPP #-}\n-- " <> byte 0xA9 <> " 2026\n\nx = 1\n"),
      testCase "no diagnostics for undecodable bytes" $ do
        let input = "-- " <> byte 0xA9 <> "\nx = 1\n"
        diagnosticsOf defaultConfig input @?= [],
      testCase "latin-1 bytes survive in a string literal and in code" $ do
        let input = "#define X 1\ns = \"" <> byte 0xE9 <> "\"\nc = X -- " <> byte 0xFF <> "\n"
        preprocessTo defaultConfig input
          @?= ("#line 1 \"<input>\"\n\ns = \"" <> byte 0xE9 <> "\"\nc = 1 -- " <> byte 0xFF <> "\n"),
      testCase "a lone continuation byte is not treated as whitespace" $ do
        -- 0xA0 is Latin-1 NBSP and 'Data.Char.isSpace'; treating it as
        -- whitespace would split a UTF-8 character in half.
        let input = "#define A" <> byte 0xA0 <> "B 1\nA" <> byte 0xA0 <> "B\n"
        preprocessTo defaultConfig input
          @?= "#line 1 \"<input>\"\n\n1\n",
      testCase "utf-8 identifiers still expand" $ do
        let input = TE.encodeUtf8 "#define caf\xe9 42\ncaf\xe9\n"
        preprocessTo defaultConfig input
          @?= TE.encodeUtf8 "#line 1 \"<input>\"\n\n42\n",
      testCase "arbitrary non-text bytes round-trip unchanged" $ do
        let payload = BS.pack [0x00, 0x80, 0xFE, 0xFF, 0xC0, 0x80, 0xED, 0xA0, 0x80]
            input = "-- " <> payload <> "\nx = 1\n"
        preprocessTo defaultConfig input
          @?= ("#line 1 \"<input>\"\n-- " <> payload <> "\nx = 1\n"),
      testCase "an undecodable include is preprocessed like any other" $ do
        let includeBytes = "-- " <> byte 0xA9 <> "\n"
        case preprocess defaultConfig {configInputFile = "root.hs"} "#include \"bad.h\"\nx = 1\n" of
          NeedInclude _ k ->
            case k (Just includeBytes) of
              Done result -> do
                [d | d <- resultDiagnostics result, diagSeverity d == Error] @?= []
                (byte 0xA9 `BS.isInfixOf` resultOutput result) @?= True
              _ -> assertFailure "expected Done"
          _ -> assertFailure "expected NeedInclude"
    ]

-- | Number of non-overlapping occurrences of a substring.
countSubstring :: BS.ByteString -> BS.ByteString -> Int
countSubstring needle = go 0
  where
    go n hay =
      case BS.breakSubstring needle hay of
        (_, rest)
          | BS.null rest -> n
          | otherwise -> go (n + 1) (BS.drop (BS.length needle) rest)

-- | A single raw byte, with no encoding applied.
byte :: Word8 -> BS.ByteString
byte b = BS.pack [b]

-- | Run 'preprocess' to completion and return the raw output bytes.
preprocessTo :: Config -> BS.ByteString -> BS.ByteString
preprocessTo cfg input =
  case preprocess cfg input of
    Done result -> resultOutput result
    _ -> error "expected Done"

diagnosticsOf :: Config -> BS.ByteString -> [Diagnostic]
diagnosticsOf cfg input =
  case preprocess cfg input of
    Done result -> resultDiagnostics result
    _ -> error "expected Done"

-- | Where a line splits into code and comment spans.
--
-- The line scanner has a fast path for a line that is one code span, and
-- it decides that with the same string- and char-literal state machine
-- the general scanner uses. A line that only looks like it opens a
-- comment must not take the fast path, and one that only looks like it
-- does not must not miss it: whether a span is code or comment decides
-- whether macros in it expand, so a disagreement is silent.
lineSpanTests :: TestTree
lineSpanTests =
  testGroup
    "line spans"
    [ expands "{- inside a string opens no comment" "x = \"a {- b\" ++ FOO\n" "x = \"a {- b\" ++ 1\n",
      expands "a brace in a char literal opens no comment" "c = '{'\n" "c = '{'\n",
      expands "-- inside a string starts no line comment" "x = \"a -- b\" ++ FOO\n" "x = \"a -- b\" ++ 1\n",
      expands "/* inside a string starts no C comment" "x = \"/*\" ++ FOO\n" "x = \"/*\" ++ 1\n",
      expands "a {-# pragma is not a comment" "{-# LANGUAGE CPP #-}\n" "{-# LANGUAGE CPP #-}\n",
      expands "a closed string leaves literal state" "x = \"a\\\\\\\\\" ++ FOO\n" "x = \"a\\\\\\\\\" ++ 1\n",
      -- The remaining three are the cases the fast path must decline.
      expands
        "a macro inside an inline block comment does not expand"
        "x = 1 {- FOO -} + FOO\n"
        "x = 1 {- FOO -} + 1\n",
      expands
        "a macro after a line comment marker does not expand"
        "x = 1 -- FOO\n"
        "x = 1 -- FOO\n",
      expands
        "a C block comment becomes spaces of the same width"
        "x = 1 /* FOO */ + FOO\n"
        "x = 1           + 1\n",
      -- A prime is lexed as an unterminated char literal, so the rest of
      -- the line is inside a literal and nothing in it expands. That is
      -- long-standing behaviour, pinned here because the fast path has to
      -- reproduce it to agree with the general scanner.
      expands "an unterminated char literal suppresses expansion" "x' = FOO\n" "x' = FOO\n",
      -- The three below are the cases where getting the literal state
      -- wrong changes the output rather than merely costing a fast path.
      -- A C comment is replaced by spaces, so which lines are inside one
      -- is visible; a Haskell comment is not, which is why these use /*.
      expands
        "a string closes before a C comment opens"
        "x = \"a\" /* FOO\nFOO\n*/\ny = FOO\n"
        "x = \"a\"       \n   \n  \ny = 1\n",
      expands
        "a char literal closes before a C comment opens"
        "c = 'x' /* FOO\nFOO\n*/\ny = FOO\n"
        "c = 'x'       \n   \n  \ny = 1\n",
      -- A line whose last byte is the first half of a two-byte sequence
      -- must not make the scanner look past the end of it. 'preprocess'
      -- promises never to raise, so an out-of-range read here would be a
      -- broken contract rather than a wrong answer.
      expands "a line ending in a lone -" "x = 1 -\nFOO\n" "x = 1 -\n1\n",
      expands "a line ending in a lone {" "x = {\nFOO\n" "x = {\n1\n",
      expands "a line ending in a lone /" "x = /\nFOO\n" "x = /\n1\n",
      expands "a line ending in a lone *" "x = 1 *\nFOO\n" "x = 1 *\n1\n",
      expands "a line that is a lone -" "-\n" "-\n",
      expands "a line that is a lone {" "{\n" "{\n",
      -- A function-like call opened inside a line comment is not a call,
      -- so the following line must not be swallowed as its continuation.
      testCase "a line comment ends the multi-line call lookahead" $
        preprocessTo defaultConfig "#define F(a) a\nx = 1 -- F(\n  2)\ny = F(3)\n"
          @?= "#line 1 \"<input>\"\n\nx = 1 -- F(\n  2)\ny = 3\n",
      -- GNU cpp -traditional, which GHC runs, does not know Haskell
      -- comments, so a quote inside a block comment opens a literal that
      -- can run past the comment's end. int-cast writes {-'-} before a
      -- promotion tick to balance the tick's quote.
      expands
        "a quote in a block comment balances a promotion tick"
        "a = {-'-} 'Tag FOO\n"
        "a = {-'-} 'Tag 1\n",
      expands "a lone promotion tick still suppresses expansion" "b = 'Tag FOO\n" "b = 'Tag FOO\n",
      expands "a closed char literal in a block comment" "f = {- 'x' -} FOO\n" "f = {- 'x' -} 1\n",
      expands "an apostrophe in a block comment opens a literal" "d = {- don't -} FOO\n" "d = {- don't -} FOO\n",
      expands "a quote in a block comment ends at the newline" "e = {- \" -}\nFOO\n" "e = {- \" -}\n1\n",
      testCase "a quote in a block comment balances a tick before a call" $
        preprocessTo defaultConfig "#define F(a) a\nx = {-'-} 'Tag F(2)\n"
          @?= "#line 1 \"<input>\"\n\nx = {-'-} 'Tag 2\n"
    ]
  where
    expands name body expected =
      testCase name $
        preprocessTo defaultConfig ("#define FOO 1\n" <> body)
          @?= ("#line 1 \"<input>\"\n\n" <> expected)

-- | Dummy QuickCheck property that always passes.
-- Added so that --quickcheck-tests flag is accepted by the test suite.
prop_dummy :: Bool
prop_dummy = True

dateTimeTest :: TestTree
dateTimeTest =
  testGroup
    "__DATE__ and __TIME__"
    [ testCase "expands to provided values" $ do
        let cfg =
              defaultConfig
                { configMacros =
                    M.fromList
                      [ ("__DATE__", "\"Mar 15 2026\""),
                        ("__TIME__", "\"12:00:00\"")
                      ]
                }
            input = TE.encodeUtf8 "__DATE__ __TIME__"
        case preprocess cfg input of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\"Mar 15 2026\" \"12:00:00\"\n"
          _ -> assertFailure "expected Done",
      testCase "defaults to unix epoch" $ do
        let cfg = defaultConfig
            input = TE.encodeUtf8 "__DATE__ __TIME__"
        case preprocess cfg input of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\"Jan  1 1970\" \"00:00:00\"\n"
          _ -> assertFailure "expected Done"
    ]

(@?=) :: (Eq a, Show a) => a -> a -> Assertion
actual @?= expected =
  if actual == expected
    then pure ()
    else assertFailure ("expected: " <> show expected <> "\n but got: " <> show actual)

mkCase :: CaseMeta -> IO TestTree
mkCase meta =
  pure $ testCase (caseId meta) (assertCase meta)

assertCase :: CaseMeta -> Assertion
assertCase meta = do
  (_, outcome, details) <- evaluateCase meta
  case outcome of
    OutcomeFail ->
      assertFailure
        ( "cpp regression in "
            <> caseId meta
            <> " ["
            <> caseCategory meta
            <> "]: "
            <> details
        )
    _ -> pure ()

linePragmaTest :: TestTree
linePragmaTest =
  testCase "include emits line pragmas" $
    case preprocess defaultConfig {configInputFile = "root.hs"} "before\n#include \"nested.inc\"\nafter" of
      NeedInclude _ k ->
        case k (Just "inside") of
          Done result -> do
            let out = C.lines (resultOutput result)
                hasIncludePragma = any (C.isSuffixOf "nested.inc\"") out
            if hasIncludePragma && "#line 3 \"root.hs\"" `elem` out
              then pure ()
              else assertFailure "expected include line pragmas in output"
          NeedInclude {} -> assertFailure "unexpected nested include in line pragma test"
      Done _ -> assertFailure "expected include continuation step"

functionMacroArgumentTest :: TestTree
functionMacroArgumentTest =
  testCase "function-like macro keeps nested argument text" $
    case preprocess defaultConfig "#define PAIR(x,y) x + y\nPAIR((1 + 2), 3)" of
      Done result ->
        resultOutput result @?= "#line 1 \"<input>\"\n\n(1 + 2) + 3\n"
      _ -> assertFailure "expected Done"

functionMacroUnclosedCallTest :: TestTree
functionMacroUnclosedCallTest =
  testCase "unterminated function-like call does not expand macro" $
    case preprocess defaultConfig "#define ID() replaced\nID(" of
      Done result ->
        resultOutput result @?= "#line 1 \"<input>\"\n\nID(\n"
      _ -> assertFailure "expected Done"

-- | Many calls that never close. Reading to the end of the file or of the line
-- again for each call takes minutes here, and reading once takes milliseconds,
-- so the time limit does not depend on the speed of the machine.
unclosedCallTimeTests :: TestTree
unclosedCallTimeTests =
  localOption (mkTimeout 20000000) $
    testGroup
      "many unclosed calls"
      [ unchanged "one on each line" (C.concat (replicate 10000 "F(\n")),
        unchanged "one on each line, inside a string that stays open" (C.concat (replicate 10000 "F(\\\"y\n")),
        unchanged "nested on one line" (C.concat (replicate 100000 "F(") <> "\n"),
        testCase "a call that closes after an unclosed one still expands" $
          preprocessTo defaultConfig (define <> "F(\nF((\nF(1\n)\n")
            @?= "#line 1 \"<input>\"\n\nF(\nF((\n1\n\n"
      ]
  where
    define = "#define F(a) a\n"
    unchanged name body =
      testCase name $
        if preprocessTo defaultConfig (define <> body) == "#line 1 \"<input>\"\n\n" <> body
          then pure ()
          else assertFailure "the output is different from the input"

emptyParameterListTests :: TestTree
emptyParameterListTests =
  testGroup
    "macro with an empty parameter list"
    [ expands "a call without arguments expands" "[E()] [E ()] [E( )]\n" "[1] [1] [1]\n",
      expands "a call in an argument expands" "F(E())\n" "<1>\n",
      expands "a call in a condition expands" "#if E() == 1\nyes\n#endif\n" "\nyes\n\n",
      expands "a name without a call stays" "E;\n" "E;\n",
      expands "a call with an argument stays" "E(x) E(,)\n" "E(x) E(,)\n",
      expands "one parameter still accepts an empty argument" "F()\n" "<>\n"
    ]
  where
    expands name body expected =
      testCase name $
        preprocessTo defaultConfig ("#define E() 1\n#define F(a) <a>\n" <> body)
          @?= ("#line 1 \"<input>\"\n\n\n" <> expected)

definedConditionSpacingTest :: TestTree
definedConditionSpacingTest =
  testCase "defined handles whitespace around parenthesized name" $
    case preprocess defaultConfig "#define FLAG 1\n#if defined   ( FLAG )\nok\n#else\nbad\n#endif" of
      Done result ->
        if "ok\n" `C.isInfixOf` resultOutput result && not ("bad\n" `C.isInfixOf` resultOutput result)
          then pure ()
          else assertFailure ("expected ok branch to be active, output was: " <> show (resultOutput result))
      _ -> assertFailure "expected Done"

-- | Operators, numbers and comments in conditions. GNU @cpp -traditional@ gives
-- each expected value.
conditionExpressionTests :: TestTree
conditionExpressionTests =
  testGroup
    "#if expressions"
    [ selects False "1&&!defined(FOO)",
      selects True "FOO==-1+2&&!0",
      selects False "(FOO >= 1L) && defined(NOPE)",
      selects True "0xFFul == 255 && 0x0A00",
      selects True "017 == 15",
      selects True "-7 / 2 == -3 && -7 % 2 == -1",
      selects False "6 & 1",
      selects True "(1 << 3 | 1) == 9 && (~0 & 6) == 6 && (5 ^ 1) == 4",
      selects True "-8 >> 1 == -4",
      selects False "1 ? 0 : 1",
      selects True "1 ? 2 : 0 ? 0 : 0",
      selects True "3 - +1 == 2",
      selects False "FOOdefined",
      selects True "FOO /* note */",
      selects False "FOO /* don't */ && defined(NOPE)"
    ]
  where
    selects expected expression =
      testCase (C.unpack expression) $
        preprocessTo defaultConfig ("#define FOO 1\n#if " <> expression <> "\nyes\n#else\nno\n#endif\n")
          @?= ("#line 1 \"<input>\"\n\n\n" <> (if expected then "yes\n\n\n\n" else "\n\nno\n\n"))

stringContinuationTests :: TestTree
stringContinuationTests =
  testGroup
    "Haskell string continuations"
    [ testCase "ordinary string accepts GCC double-backslash continuation" $
        assertPreprocessOutput
          gccStringContinuationInput
          (C.unlines ["#line 1 \"<input>\"", "x = \"a\\       \\b\"", ""]),
      testCase "ordinary string preserves GHC single-backslash gap" $
        assertPreprocessOutput
          ghcStringGapInput
          (C.unlines ["#line 1 \"<input>\"", "x = \"a\\", "       \\b\""]),
      testCase "ordinary string splices single backslash with no gap close" $
        assertPreprocessOutput
          singleBackslashSpliceInput
          (C.unlines ["#line 1 \"<input>\"", "x = \"a       b\"", ""]),
      testCase "function macro argument accepts GCC double-backslash continuation" $
        assertPreprocessOutput
          gccStringContinuationMacroInput
          (C.unlines ["#line 1 \"<input>\"", "", "x = \"a\\       \\b\"", ""]),
      testCase "function macro argument preserves GHC single-backslash gap" $
        assertPreprocessOutput
          ghcStringGapMacroInput
          (C.unlines ["#line 1 \"<input>\"", "", "x = \"a\\", "       \\b\""]),
      testCase "GCC continuation tracks string gaps across concatenation" $
        assertPreprocessOutput
          gccStringContinuationConcatInput
          (C.unlines ["#line 1 \"<input>\"", "x = \"a\\       \\\" <> y <> \"\\n\\       \\b\"", "", ""]),
      testCase "double backslash outside strings is not line-spliced" $
        assertPreprocessOutput
          nonStringDoubleBackslashInput
          (C.unlines ["#line 1 \"<input>\"", "", "x = foo \\\\", "       bar"])
    ]

-- | GHC takes source positions from the output lines, so each line that follows
-- one of these must keep its number. GNU @cpp -traditional@ gives the same
-- numbers.
outputLineTests :: TestTree
outputLineTests =
  testGroup
    "output lines stay in step with the source"
    [ keeps "a call that drops an argument over many lines" "#define K(a) 1\nx = K(a\nb\nc) + 2\nend\n" "\nx = 1 + 2\n\n\nend\n",
      keeps "a call that keeps an argument over many lines" "#define K(a) <a>\nK(a\nb)\nend\n" "\n<a\nb>\nend\n",
      keeps "an argument list that starts on the next line" "#define K(a) <a>\nK\n(1)\nend\n" "\n<1>\n\nend\n",
      keeps "a call that repeats an argument over many lines" "#define D(a) a a\nD(a\nb)\nend\n" "\na\nb a\nb\n#line 4 \"<input>\"\nend\n",
      keeps "a call with a comma in a string" "#define K(s) {- -}\nf =\n  K(\"a\" ++\n    \", b\" ++\n    \"c\")\n  case\n" "\nf =\n  {- -}\n\n\n  case\n",
      keeps "a spliced string" "s = \"a\\\n  b\"\nend\n" "s = \"a  b\"\n\nend\n",
      keeps "a joined code line" "a, b, \\\nc :: Int\nend\n" "a, b, c :: Int\n\nend\n",
      keeps "three joined code lines" "#define K 5\na \\\nK \\\nb\nend\n" "\na 5 b\n\n\nend\n",
      keeps "a code line after a line comment that ends in a backslash" "f' 1 = f'' 1 -- \\\nf' 2 = f'' 2\nend\n" "f' 1 = f'' 1 -- \\\nf' 2 = f'' 2\nend\n",
      keeps "a string gap after a line inside the string" "s = \"a\\\n  \\b\\\n  \\c\"\nend\n" "s = \"a\\\n  \\b\\\n  \\c\"\nend\n",
      keeps "a spliced string inside a call over many lines" "#define K(a) 1\nK(\"a\\\n  b\" ++\n  c)\nend\n" "\n1\n\n\nend\n",
      keeps "an unmatched #endif" "a\n#endif\nend\n" "a\n\nend\n",
      keeps "an unmatched #else" "a\n#else\nb\n#define X\n#endif\nend\n" "a\n\n\n\n\nend\n",
      testCase "a missing include" $
        case preprocess defaultConfig "a\n#include \"no.h\"\nend\n" of
          NeedInclude _ k
            | Done result <- k Nothing -> resultOutput result @?= "#line 1 \"<input>\"\na\n\nend\n"
          _ -> assertFailure "expected one include request",
      testCase "a repeated argument after #line keeps the file name" $
        assertPreprocessOutput
          "#define D(a) a a\n#line 9 \"b.hs\"\nD(a\nb)\nend\n"
          "#line 1 \"<input>\"\n\n#line 9 \"b.hs\"\na\nb a\nb\n#line 11 \"b.hs\"\nend\n"
    ]
  where
    keeps name input expected =
      testCase name (assertPreprocessOutput input ("#line 1 \"<input>\"\n" <> expected))

assertPreprocessOutput :: BS.ByteString -> BS.ByteString -> Assertion
assertPreprocessOutput input expected =
  case preprocess defaultConfig input of
    Done result -> resultOutput result @?= expected
    _ -> assertFailure "expected Done"

tokenPastingTests :: TestTree
tokenPastingTests =
  testGroup
    "token pasting"
    [ testCase "CCALL macro expands stringizing and token pasting" $
        case preprocess defaultConfig ccallMacroInput of
          Done result ->
            if "foreign import ccall unsafe \"foo\"" `C.isInfixOf` resultOutput result
              && "c_foo :: Int -> IO Int" `C.isInfixOf` resultOutput result
              then pure ()
              else assertFailure ("expected CCALL expansion in output, got: " <> show (resultOutput result))
          _ -> assertFailure "expected Done",
      testCase "token pasting joins both sides without expanding arguments first" $
        case preprocess defaultConfig tokenPasteRawArgInput of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\n\nXY\n"
          _ -> assertFailure "expected Done",
      testCase "token pasting result is rescanned for further macro expansion" $
        case preprocess defaultConfig tokenPasteRescanInput of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\n\n42\n"
          _ -> assertFailure "expected Done",
      testCase "token pasting supports prefix and suffix forms" $
        case preprocess defaultConfig tokenPasteAffixInput of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\n\nleft right\n"
          _ -> assertFailure "expected Done",
      testCase "token pasting supports chained concatenation" $
        case preprocess defaultConfig tokenPasteChainedInput of
          Done result ->
            resultOutput result @?= "#line 1 \"<input>\"\n\nfoobar\n"
          _ -> assertFailure "expected Done",
      testCase "token pasting survives Haskell block comments in arguments" $
        case preprocess defaultConfig tokenPasteHsCommentInput of
          Done result ->
            resultOutput result
              @?= "#line 1 \"<input>\"\n\n{-# INLINE _bar #-}; _bar :: LensP Foo Baz{-comment-}; _bar = lens bar $ \\ Foo {..} bar_ -> Foo {bar = bar_, ..}\n"
          _ -> assertFailure "expected Done"
    ]

ccallLineCommentTest :: TestTree
ccallLineCommentTest =
  testCase "CCALL macro with -- comment in argument list" $
    case preprocess defaultConfig ccallLineCommentInput of
      Done result ->
        if "foreign import ccall unsafe \"xls_wb_sheetcount\"" `C.isInfixOf` resultOutput result
          && "c_xls_wb_sheetcount :: XLSWorkbook -> IO CInt" `C.isInfixOf` resultOutput result
          && " -- Int32" `C.isInfixOf` resultOutput result
          then pure ()
          else assertFailure ("expected CCALL expansion with line comment, got: " <> show (resultOutput result))
      _ -> assertFailure "expected Done"

pragmaOnceTest :: TestTree
pragmaOnceTest =
  testCase "#pragma once skips repeated includes" $
    case preprocess defaultConfig {configInputFile = "root.hs"} "#include \"guarded.inc\"\n#include \"guarded.inc\"\nafter" of
      NeedInclude _ k1 ->
        case k1 (Just "#pragma once\ninside") of
          NeedInclude {} -> assertFailure "second include should be skipped"
          Done result -> do
            let output = resultOutput result
            if countSubstring "inside" output == 1 && "after\n" `C.isSuffixOf` output
              then pure ()
              else assertFailure ("expected guarded include once, got: " <> show output)
      Done _ -> assertFailure "expected include continuation step"

-- | Rescanning of macro expansion results, and the C standard's
-- non-recursive-expansion ("blue paint") rule that keeps it terminating.
--
-- These live here rather than in the progress corpus because cpphs, the
-- oracle that corpus compares against, has no recursion guard and diverges
-- on every self-referential case below.
macroRescanTests :: TestTree
macroRescanTests =
  testGroup
    "macro rescanning"
    [ testCase "self-referential object macro expands exactly once" $
        assertPreprocessOutput
          (C.unlines ["#define SELF SELF", "e = SELF"])
          (C.unlines ["#line 1 \"<input>\"", "", "e = SELF"]),
      testCase "self-referential object macro keeps surrounding tokens" $
        assertPreprocessOutput
          (C.unlines ["#define SELF x + SELF", "e = SELF"])
          (C.unlines ["#line 1 \"<input>\"", "", "e = x + SELF"]),
      testCase "self-referential function macro expands exactly once" $
        assertPreprocessOutput
          (C.unlines ["#define REC(x) REC(x)", "f = REC(1)"])
          (C.unlines ["#line 1 \"<input>\"", "", "f = REC(1)"]),
      testCase "mutually recursive function macros terminate" $
        assertPreprocessOutput
          (C.unlines ["#define PING(x) PONG(x)", "#define PONG(x) PING(x)", "g = PING(2)"])
          (C.unlines ["#line 1 \"<input>\"", "", "", "g = PING(2)"]),
      testCase "paint does not leak into a nested call of the same macro" $
        assertPreprocessOutput
          (C.unlines ["#define F(x) (x)", "#define G(x) F(x) + F(F(x))", "h = G(3)"])
          (C.unlines ["#line 1 \"<input>\"", "", "", "h = (3) + ((3))"])
    ]

-- | GHC runs the system C preprocessor, which does not know Haskell
-- comments. Thus a directive inside @{- ... -}@ is live. Each expected
-- output is the output of @ghc -E -cpp@ for the same input.
pragmaInsideBlockCommentTests :: TestTree
pragmaInsideBlockCommentTests =
  testGroup
    "directive inside a Haskell block comment"
    [ testCase "#define inside a comment defines the macro" $
        assertPreprocessOutput
          (C.unlines ["{-", "#define S_IXUSR 00100", "-}", "x = S_IXUSR"])
          (C.unlines ["#line 1 \"<input>\"", "{-", "", "-}", "x = 00100"]),
      testCase "#if 0 inside a comment removes its lines" $
        case preprocess defaultConfig pragmaInBlockCommentInput of
          Done result -> do
            resultDiagnostics result @?= []
            resultOutput result
              @?= "#line 1 \"<input>\"\n{-\n\n\n\n-}\nlive\n"
          _ -> assertFailure "expected Done",
      testCase "a pragma inside a comment does not stop the next directives" $
        case preprocess defaultConfig pragmaInBlockCommentElseInput of
          Done result -> do
            resultDiagnostics result @?= []
            resultOutput result
              @?= "#line 1 \"<input>\"\n{-\n{-# INLINABLE foo #-}\n\n\n\nalso kept\n\n-}\nlive\n"
          _ -> assertFailure "expected Done"
    ]

pragmaInBlockCommentInput :: BS.ByteString
pragmaInBlockCommentInput =
  C.unlines
    [ "{-",
      "#if 0",
      "{-# INLINABLE foo #-}",
      "#endif",
      "-}",
      "live"
    ]

pragmaInBlockCommentElseInput :: BS.ByteString
pragmaInBlockCommentElseInput =
  C.unlines
    [ "{-",
      "{-# INLINABLE foo #-}",
      "#if 0",
      "kept",
      "#else",
      "also kept",
      "#endif",
      "-}",
      "live"
    ]

ccallLineCommentInput :: BS.ByteString
ccallLineCommentInput =
  C.unlines
    [ "#define CCALL(name,signature) \\",
      "foreign import ccall unsafe #name \\",
      "    c_##name :: signature",
      "",
      "CCALL(xls_wb_sheetcount, XLSWorkbook -> IO CInt -- Int32)"
    ]

ccallMacroInput :: BS.ByteString
ccallMacroInput =
  C.unlines
    [ "#define CCALL(name,signature) \\",
      "foreign import ccall unsafe #name \\",
      "    c_##name :: signature",
      "",
      "CCALL(foo, Int -> IO Int)"
    ]

tokenPasteRawArgInput :: BS.ByteString
tokenPasteRawArgInput =
  C.unlines
    [ "#define X Y",
      "#define JOIN(a,b) a##b",
      "JOIN(X,Y)"
    ]

tokenPasteRescanInput :: BS.ByteString
tokenPasteRescanInput =
  C.unlines
    [ "#define VALUE 42",
      "#define JOIN(a,b) a##b",
      "JOIN(VAL,UE)"
    ]

tokenPasteAffixInput :: BS.ByteString
tokenPasteAffixInput =
  C.unlines
    [ "#define PREFIX(name) left##name",
      "#define SUFFIX(name) name##right",
      "PREFIX() SUFFIX()"
    ]

tokenPasteChainedInput :: BS.ByteString
tokenPasteChainedInput =
  C.unlines
    [ "#define CHAIN(a,b,c) a##b##c",
      "CHAIN(foo,bar,)"
    ]

tokenPasteHsCommentInput :: BS.ByteString
tokenPasteHsCommentInput =
  C.unlines
    [ "#define LENS(S,F,A) {-# INLINE _/**/F #-}; _/**/F :: LensP S A; _/**/F = lens F $ \\ S {..} F/**/_ -> S {F = F/**/_, ..}",
      "LENS(Foo,bar,Baz{-comment-})"
    ]

gccStringContinuationInput :: BS.ByteString
gccStringContinuationInput =
  C.unlines
    [ "x = \"a\\\\",
      "       \\b\""
    ]

ghcStringGapInput :: BS.ByteString
ghcStringGapInput =
  C.unlines
    [ "x = \"a\\",
      "       \\b\""
    ]

singleBackslashSpliceInput :: BS.ByteString
singleBackslashSpliceInput =
  C.unlines
    [ "x = \"a\\",
      "       b\""
    ]

gccStringContinuationMacroInput :: BS.ByteString
gccStringContinuationMacroInput =
  C.unlines
    [ "#define ID(x) x",
      "x = ID(\"a\\\\",
      "       \\b\")"
    ]

ghcStringGapMacroInput :: BS.ByteString
ghcStringGapMacroInput =
  C.unlines
    [ "#define ID(x) x",
      "x = ID(\"a\\",
      "       \\b\")"
    ]

gccStringContinuationConcatInput :: BS.ByteString
gccStringContinuationConcatInput =
  C.unlines
    [ "x = \"a\\\\",
      "       \\\" <> y <> \"\\n\\\\",
      "       \\b\""
    ]

nonStringDoubleBackslashInput :: BS.ByteString
nonStringDoubleBackslashInput =
  C.unlines
    [ "#define ID(x) x",
      "x = ID(foo \\\\",
      "       bar)"
    ]
