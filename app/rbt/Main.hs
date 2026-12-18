{-# LANGUAGE TemplateHaskell #-}

module Main where

import Etna.Lib hiding (run)
import qualified Etna.Lib
import Case (Sexp (..), parseOne, render, showToCase)
import Data.List (isPrefixOf, lookup)
import Data.Maybe
import Strategy.Correct as Correct
import Strategy.Falsify as Falsify
import Strategy.FalsifyCBC as FalsifyCBC
import Strategy.FalsifyCBC2 as FalsifyCBC2
import Strategy.FalsifyGbE as FalsifyGbE
import Strategy.Hedgehog as Hedgehog
import Strategy.HedgehogCBC as HedgehogCBC
import Strategy.HedgehogCBC2 as HedgehogCBC2
import Strategy.HedgehogGbE as HedgehogGbE
import Strategy.Lean as Lean
import Strategy.LeanRev as LeanRev
import Strategy.Quick as Quick
import Strategy.QuickCBC as QuickCBC
import Strategy.QuickGbE as QuickGbE
import Strategy.Small as Small
import Strategy.SmallRev as SmallRev
import System.Environment (getArgs)

-- Shadows Etna.Lib.run (which mkMain's generated main resolves to here):
-- every counterexample is normalized into one replayable case, in the same
-- s-expression form as etna.toml's witnesses and rbt-serialized's inputs.
-- `show` renders tuples with commas, the empty tree as (E) and the colors
-- as (R)/(B); Case.showToCase converts all of these, so
-- `etna experiment check`/`--crosscheck` can read the case back through the
-- workload's `test` capability. The *Rev strategies take their input in
-- Strategy.SpecRev's reversed component order, so their cases are permuted
-- back into the property's canonical order first.
run :: (String, String, String) -> Maybe Double -> IO Result -> IO ()
run info@(_, strategy, prop) timeout test =
  Etna.Lib.run info timeout (formatResult <$> test)
  where
    revOrder = strategy == "LeanRev" || strategy == "SmallRev"
    formatResult r@Result {counterexample = cex, pre_counterexample = pre}
      | null cex = r {pre_counterexample = fmt pre}
      | otherwise = r {counterexample = fmt cex, pre_counterexample = fmt pre}
      where
        fmt s
          | null s = s
          | revOrder, Just perm <- lookup (stripPropPrefix prop) revPerms = case parseOne (showToCase s) of
            Just (List xs) | length xs == length perm -> render (List [xs !! i | i <- perm])
            _ -> showToCase s
          | otherwise = showToCase s

    stripPropPrefix p
      | "prop_" `isPrefixOf` p = drop 5 p
      | otherwise = p

    -- Strategy.SpecRev runs each property over the reversed input order
    -- shown here; canonical order is the S.prop_* call's argument tuple,
    -- given as indices into the reversed case.
    revPerms :: [(String, [Int])]
    revPerms =
      [ ("InsertValid", [2, 0, 1]),
        ("DeleteValid", [1, 0]),
        ("InsertPost", [3, 0, 1, 2]),
        ("DeletePost", [2, 0, 1]),
        ("InsertModel", [2, 0, 1]),
        ("DeleteModel", [1, 0]),
        ("InsertInsert", [4, 0, 1, 2, 3]),
        ("InsertDelete", [3, 0, 1, 2]),
        ("DeleteInsert", [3, 0, 1, 2]),
        ("DeleteDelete", [2, 0, 1])
      ]

$( mkMain
     ( return
         [ "Correct",
           "Falsify",
           "FalsifyCBC",
           "FalsifyCBC2",
           "FalsifyGbE",
           "Hedgehog",
           "HedgehogCBC",
           "HedgehogCBC2",
           "HedgehogGbE",
           "Lean",
           "LeanRev",
           "Quick",
           "QuickCBC",
           "QuickGbE",
           "Small",
           "SmallRev"
         ]
     )
     (allProps "src/Spec.hs")
 )
