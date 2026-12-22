-- | Find inputs for which the time is not proportional to the length.
--
-- NUL bytes divide the standard input into a start, a middle, and an end. The
-- target repeats the middle until the source has approximately 32 KiB. Thus a
-- small input that the fuzzer can find easily becomes a large source, and a
-- quadratic algorithm exceeds the time limit. Without a NUL byte, the full
-- input is the middle.
--
-- A large source from this target cannot have a long chain of different
-- macros. Such a chain can make an exponential output, which each C
-- preprocessor makes.
module Main (main) where

import Aihc.Cpp (Result, Step (..), defaultConfig, preprocess)
import Control.DeepSeq (rnf)
import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import System.Environment (getArgs)

-- | With the argument @--print@, write the large source and do not
-- preprocess it.
main :: IO ()
main = do
  source <- enlarge <$> BS.getContents
  arguments <- getArgs
  if arguments == ["--print"]
    then BS.putStr source
    else when (BS.length source <= 2 * size) $ evaluate (rnf (run (preprocess defaultConfig source)))

run :: Step -> Result
run (Done result) = result
run (NeedInclude _ continue) = run (continue Nothing)

size :: Int
size = 32768

enlarge :: BS.ByteString -> BS.ByteString
enlarge input =
  case C.split '\0' input of
    start : middle : end -> BS.concat (start : repeated middle : end)
    parts -> repeated (BS.concat parts)
  where
    repeated part
      | BS.null part = part
      | otherwise = BS.concat (replicate (size `div` BS.length part) part)
