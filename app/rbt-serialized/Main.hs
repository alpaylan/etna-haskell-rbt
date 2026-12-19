-- | The `test` capability runner: replays cases through the properties.
--
-- Usage: rbt-serialized <inputs> <property>
--
-- `<inputs>` is the path of a file holding the inputs as one s-expression
-- list, `(s1 s2 ...)`, each element one case in the workload's own format
-- (the same form as etna.toml's `witnesses` and the strategies'
-- counterexamples). If the path does not exist, the argument itself is
-- taken as the s-expression text.
--
-- Runs the property over the cases in order, stopping at the first
-- failure, and prints one JSON result line on stdout:
--   {"status": "found_bug", "tests": N, "discarded": D, "time": "<n>ns",
--    "counterexample": "<the failing case>"}
--   {"status": "passed", "tests": N, "discarded": D, "time": "<n>ns"}
--
-- A case whose precondition doesn't hold counts as discarded.
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Case (Sexp (..), parseOne, render)
import Data.Aeson (encode, object, (.=))
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Impl (Color (..), Tree (..))
import Spec
import System.Clock (Clock (..), TimeSpec, diffTimeSpec, getTime, timeSpecAsNanoSecs)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inputs, property] -> do
      isFile <- doesFileExist inputs
      content <- if isFile then readFile inputs else pure inputs
      start <- getTime Monotonic
      case (parseOne content, lookup (stripProp property) mmap) of
        (_, Nothing) -> abort start ("unknown property: " ++ property)
        -- The inputs are one s-expression list, `(s1 s2 ...)`, whose
        -- elements are the cases.
        (Just (List cases), Just task) -> go start task 0 0 cases
        (Nothing, _) -> abort start ("could not parse the inputs as an s-expression list: " ++ content)
        (Just _, _) -> abort start ("the inputs are not an s-expression list: " ++ content)
    _ -> do
      hPutStrLn stderr "Usage: rbt-serialized <inputs> <property>"
      hPutStrLn stderr "Tests should be an s-expression that is a list of test cases."
      exitWith (ExitFailure 2)

-- Walk the cases in order, stopping at the first failing postcondition.
go :: TimeSpec -> (Sexp -> Either String (Bool, Bool)) -> Int -> Int -> [Sexp] -> IO ()
go start task !passed !discarded (sx : rest) =
  case task sx of
    Left err -> abort start err
    Right (pre, post)
      | not pre -> go start task passed (discarded + 1) rest
      | post -> go start task (passed + 1) discarded rest
      | otherwise -> do
          emit
            start
            [ "status" .= ("found_bug" :: String),
              "tests" .= (passed + discarded + 1),
              "discarded" .= discarded,
              "counterexample" .= render sx
            ]
          exitWith (ExitFailure 1)
go start _ !passed !discarded [] =
  emit
    start
    [ "status" .= ("passed" :: String),
      "tests" .= (passed + discarded),
      "discarded" .= discarded
    ]

abort :: TimeSpec -> String -> IO a
abort start err = do
  emit
    start
    [ "status" .= ("aborted" :: String),
      "error" .= err,
      "tests" .= (0 :: Int),
      "discarded" .= (0 :: Int)
    ]
  exitWith (ExitFailure 1)

emit :: TimeSpec -> [Pair] -> IO ()
emit start fields = do
  now <- getTime Monotonic
  let ns = timeSpecAsNanoSecs (diffTimeSpec now start)
  BLC.putStrLn (encode (object (fields ++ ["time" .= (show ns ++ "ns")])))

-- The task's property name, with the solve runner's `prop_` prefix if present.
stripProp :: String -> String
stripProp p
  | "prop_" `isPrefixOf` p = drop 5 p
  | otherwise = p

----------

-- | The input of a property, read from one case s-expression.
class CaseInput a where
  fromCase :: Sexp -> Either String a

instance CaseInput RBT where
  fromCase (Atom "E") = pure E
  fromCase (List [Atom "E"]) = pure E
  fromCase (List [Atom "T", c, l, k, v, r]) = T <$> fromCase c <*> fromCase l <*> fromCase k <*> fromCase v <*> fromCase r
  fromCase sx = Left ("not a tree: " ++ render sx)

instance CaseInput Color where
  fromCase (Atom "R") = pure R
  fromCase (Atom "B") = pure B
  fromCase (List [Atom "R"]) = pure R
  fromCase (List [Atom "B"]) = pure B
  fromCase sx = Left ("not a color: " ++ render sx)

instance CaseInput Key where
  fromCase sx = Key <$> readInt sx

instance CaseInput Val where
  fromCase sx = Val <$> readInt sx

instance (CaseInput a, CaseInput b) => CaseInput (a, b) where
  fromCase (List [x, y]) = (,) <$> fromCase x <*> fromCase y
  fromCase sx = Left ("expected a 2-component case, got: " ++ render sx)

instance (CaseInput a, CaseInput b, CaseInput c) => CaseInput (a, b, c) where
  fromCase (List [x, y, z]) = (,,) <$> fromCase x <*> fromCase y <*> fromCase z
  fromCase sx = Left ("expected a 3-component case, got: " ++ render sx)

instance (CaseInput a, CaseInput b, CaseInput c, CaseInput d) => CaseInput (a, b, c, d) where
  fromCase (List [x, y, z, w]) = (,,,) <$> fromCase x <*> fromCase y <*> fromCase z <*> fromCase w
  fromCase sx = Left ("expected a 4-component case, got: " ++ render sx)

instance (CaseInput a, CaseInput b, CaseInput c, CaseInput d, CaseInput e) => CaseInput (a, b, c, d, e) where
  fromCase (List [x, y, z, w, v]) = (,,,,) <$> fromCase x <*> fromCase y <*> fromCase z <*> fromCase w <*> fromCase v
  fromCase sx = Left ("expected a 5-component case, got: " ++ render sx)

readInt :: Sexp -> Either String Int
readInt (Atom s)
  | [(n, rest)] <- reads s,
    all isSpace rest = pure n
readInt sx = Left ("not an integer: " ++ render sx)

----------

-- | Each property's task, run over one case: (precondition, postcondition).
mmap :: [(String, Sexp -> Either String (Bool, Bool))]
mmap =
  [ entry "InsertValid" prop_InsertValid,
    entry "DeleteValid" prop_DeleteValid,
    entry "InsertPost" prop_InsertPost,
    entry "DeletePost" prop_DeletePost,
    entry "InsertModel" prop_InsertModel,
    entry "DeleteModel" prop_DeleteModel,
    entry "InsertInsert" prop_InsertInsert,
    entry "InsertDelete" prop_InsertDelete,
    entry "DeleteInsert" prop_DeleteInsert,
    entry "DeleteDelete" prop_DeleteDelete
  ]
  where
    entry :: CaseInput a => String -> (a -> (Bool, Bool)) -> (String, Sexp -> Either String (Bool, Bool))
    entry name prop = (name, \sx -> prop <$> fromCase sx)
