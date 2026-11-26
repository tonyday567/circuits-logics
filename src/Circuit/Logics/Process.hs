-- | Judgment processes: streaming machines that emit multi-valued logic.
--
-- @Moore obs H3@ is the flagship shape — Moore machines whose timeline
-- is a sequence of epistemic verdicts. This module is a compile target for
-- agent/sensor/parser-style \"are we decided yet?\" stories on top of
-- @Circuit.Channel@.
module Circuit.Logics.Process
  ( -- * Threshold judges
    voteH3,
    voteLatchH3,

    -- * Combinators on H3 streams
    latchProc,

    -- * Gödel degree process
    ewmaGoedel,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Circuit.Logics.Combine (latchH3)
import Circuit.Logics.Goedel (Goedel (..), mkGoedel)
import Circuit.Logics.H3 (H3 (..))

-- | Majority-style judge on @Bool@ votes. Supply @(0,0)@ as the initial
-- channel for a fresh vote.
--
-- Emits @HTrue@ / @HFalse@ once one side reaches threshold @k@ and leads;
-- otherwise @HUnknown@. Verdicts are revisable if the other side catches up
-- (no latch).
voteH3 :: Int -> Moore (,) (Int, Int) (->) Bool H3
voteH3 k = Channel (uncurry step) (\s -> ((), extract s))
  where
    step (y, n) True = (y + 1, n)
    step (y, n) False = (y, n + 1)
    extract (y, n)
      | y >= k && y > n = HTrue
      | n >= k && n > y = HFalse
      | otherwise = HUnknown

-- | Like 'voteH3' but freezes the first decided verdict. Supply
-- @Left (0,0)@ as the initial channel.
voteLatchH3 :: Int -> Moore (,) (Either (Int, Int) H3) (->) Bool H3
voteLatchH3 k = Channel step (\s -> ((), extract s))
  where
    step (Left yn, b) =
      case extractOpen (stepOpen yn b) of
        HUnknown -> Left (stepOpen yn b)
        v -> Right v
    step (Right v, _) = Right v
    extract (Left yn) = extractOpen yn
    extract (Right v) = v

    stepOpen (y, n) True = (y + 1, n)
    stepOpen (y, n) False = (y, n + 1)
    extractOpen (y, n)
      | y >= k && y > n = HTrue
      | n >= k && n > y = HFalse
      | otherwise = HUnknown

-- | Running latch over a visible-channel H3 process. The composite seed pairs
-- the source seed with an initial verdict, normally 'HUnknown'.
latchProc :: Moore (,) s (->) a H3 -> Moore (,) (s, H3) (->) a H3
latchProc (Channel k o) =
  Channel
    ( \((s, v), a) ->
        let s' = k (s, a)
            v' = latchH3 v (snd (o s'))
         in (s', v')
    )
    (\(_, v) -> ((), v))

-- | Exponentially weighted moving average of @[0,1]@ samples as Gödel degrees.
-- Supply the initial unsmoothed degree as the runner seed.
--
-- @ewmaGoedel alpha@ uses smoothing factor @alpha ∈ (0,1]@.
ewmaGoedel :: Double -> Moore (,) Double (->) Double (Goedel Double)
ewmaGoedel alpha = Channel (uncurry step) (\s -> ((), mkGoedel s))
  where
    step s x = (1 - alpha) * s + alpha * clamp x
    clamp x = max 0 (min 1 x)
