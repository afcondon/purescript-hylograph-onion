-- | Minimal pure seeded PRNG for deterministic visual noise.
-- |
-- | Uses a linear congruential generator. Not cryptographic — fine for
-- | plotter wobble and watercolour polygon deformation where all that
-- | matters is that it looks organic and renders the same on every page load.
module Onion.Prng
  ( Seed
  , next
  , range
  , gaussian
  , split
  ) where

import Prelude

import Data.Int as Int

-- | PRNG state. Pass explicitly through pure computations.
type Seed = Int

-- | Step the generator. Returns a value in [0, 1) and the next seed.
next :: Seed -> { value :: Number, seed :: Seed }
next s =
  let s' = (s * 1103515245 + 12345) `mod` 2147483647
      a  = if s' < 0 then -s' else s'
  in { value: Int.toNumber a / 2147483647.0, seed: s' }

-- | Value in [lo, hi).
range :: Number -> Number -> Seed -> { value :: Number, seed :: Seed }
range lo hi s =
  let r = next s
  in { value: lo + r.value * (hi - lo), seed: r.seed }

-- | Approximate Gaussian (mean 0, stddev ~0.2) via central limit theorem.
-- | Average of 3 uniform samples, centred to [-0.5, 0.5].
gaussian :: Seed -> { value :: Number, seed :: Seed }
gaussian s0 =
  let r1 = next s0
      r2 = next r1.seed
      r3 = next r2.seed
  in { value: (r1.value + r2.value + r3.value) / 3.0 - 0.5, seed: r3.seed }

-- | Fork a seed into two independent streams. Useful when two algorithms
-- | need independent noise from the same starting point.
split :: Seed -> { left :: Seed, right :: Seed }
split s =
  let r1 = next s
      r2 = next r1.seed
  in { left: r1.seed, right: r2.seed }
