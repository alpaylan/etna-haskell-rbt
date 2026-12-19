-- | Seed plumbing for the QuickCheck strategies.
--
-- The solve runner exports ETNA_SEED when etna passes its per-trial seed
-- (Etna.Lib.applySeedFlag, from the `--seed N` flag). QuickCheck is seeded
-- through its own `replay` argument, so the same seed reproduces the same
-- trial: the same tests count and the same counterexample. Without a seed,
-- the arguments are exactly as before.
module Seed (qcSeeded) where

import GHC.IO (unsafePerformIO)
import System.Environment (lookupEnv)
import Test.QuickCheck (Args (..))
import Test.QuickCheck.Random (mkQCGen)
import Text.Read (readMaybe)

-- The seed from the runner's `--seed N` flag, if any.
etnaSeed :: Maybe Int
etnaSeed = unsafePerformIO (fmap (>>= (readMaybe :: String -> Maybe Int)) (lookupEnv "ETNA_SEED"))
{-# NOINLINE etnaSeed #-}

-- QuickCheck's own seeding: `replay` fixes the generator the run starts
-- from. The generators here are size-independent (fixed depth budgets),
-- so the size coordinate stays at 0, the unseeded first-test size.
qcSeeded :: Args -> Args
qcSeeded args = case etnaSeed of
  Nothing -> args
  Just n -> args {replay = Just (mkQCGen n, 0)}
