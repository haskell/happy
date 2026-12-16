module Main where

import qualified Data.Map as Map
import Data.Maybe (fromJust)
import System.Exit (exitFailure)
import Issue356
import Issue356Data (Token(..))

main :: IO ()
main = do
  check [TokComma, TokInt 1, TokComma] [1]
  check [TokSemi, TokInt 2, TokSemi] [2]
  where
    check toks expected =
      case doParse (map (:[]) toks) of
        ParseOK r f ->
          let res = decode (fromJust . flip Map.lookup f) r :: [Int]
          in if res == expected
             then return ()
             else putStrLn ("Unexpected result: " ++ show res) >> exitFailure
        _ -> putStrLn "Parse failed" >> exitFailure
