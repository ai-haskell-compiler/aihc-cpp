-- | Preprocess the standard input.
--
-- The run fails when 'preprocess' raises an exception, or uses too much time
-- or memory.
module Main (main) where

import Aihc.Cpp (Result, Step (..), defaultConfig, preprocess)
import Control.DeepSeq (rnf)
import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

main :: IO ()
main = do
  source <- BS.getContents
  evaluate (rnf (run source))

-- | The first includes of a run get the source itself, so that the target
-- also covers nested files. The limit stops an endless recursion, which is
-- the duty of the caller of the library.
run :: ByteString -> Result
run source = go (3 :: Int) (preprocess defaultConfig source)
  where
    go _ (Done result) = result
    go n (NeedInclude _ continue)
      | n > 0 = go (n - 1) (continue (Just source))
      | otherwise = go n (continue Nothing)
