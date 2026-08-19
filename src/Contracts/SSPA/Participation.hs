{-# LANGUAGE GADTs #-}  -- trackerOf pattern-matches the Obs GADT

-- | SVSP \/ SSPA Participation products (13xx).
module Contracts.SSPA.Participation
  ( -- * Constructors
    tracker, outperf, bonus, bonusOutperf, twinWin
    -- * Classification
  , asTracker, asOutperf, asBonus, asBonusOutperf, asTwinWin
  ) where

import Prelude hiding (and, or)
import Contracts
import Contracts.SSPA.Util
import Derivatives (OptionKind (..), european, down_and_out)
import Control.Monad (guard)

-- | Tracker Certificate (1300): 1:1 participation, the underlying delivered at
-- maturity.
tracker :: Time     -- ^ Maturity
        -> Contract -- ^ Underlying
        -> Contract -- ^ Tracker Certificate
tracker t u = when (at t) u

-- | Outperformance Certificate (1310): a plain 1:1 tracker plus disproportionate
-- participation (an extra call, scaled by @participation - 1@) in the rise
-- above the strike.
outperf :: Time     -- ^ Maturity
        -> Double   -- ^ Strike Price
        -> Double   -- ^ Participation Rate (> 1 for genuine outperformance)
        -> Currency -- ^ Currency
        -> Contract -- ^ Underlying
        -> Contract -- ^ Outperformance Certificate
outperf t s part c u = tracker t u `and` times (part - 1) (european Call t s c u)

-- | Bonus Certificate (1320): a plain 1:1 tracker plus a long down-and-out put
-- at the strike, providing a bonus floor at the strike as long as the barrier
-- holds.
bonus :: Time     -- ^ Maturity
      -> Double   -- ^ Strike Price / Bonus Level
      -> Double   -- ^ Barrier
      -> Currency -- ^ Currency
      -> Contract -- ^ Underlying
      -> Contract -- ^ Bonus Certificate
bonus t s b c u = tracker t u `and` down_and_out b u (european Put t s c u)

-- | Bonus Outperformance Certificate (1330): 'outperf' (1310) and 'bonus'
-- (1320) combined -- a tracker, disproportionate upside call, and a
-- bonus-floor down-and-out put, all struck at the same level.
bonusOutperf :: Time     -- ^ Maturity
             -> Double   -- ^ Strike Price
             -> Double   -- ^ Participation Rate
             -> Double   -- ^ Barrier
             -> Currency -- ^ Currency
             -> Contract -- ^ Underlying
             -> Contract -- ^ Bonus Outperformance Certificate
bonusOutperf t s part b c u =
  tracker t u
    `and` times (part - 1) (european Call t s c u)
    `and` down_and_out b u (european Put t s c u)

-- | Twin Win Certificate (1340): a plain 1:1 tracker plus a mirrored long
-- down-and-out put (scaled by the mirror participation rate, typically 2.0),
-- converting downside moves below the strike into gains as long as the
-- barrier holds.
twinWin :: Time     -- ^ Maturity
        -> Double   -- ^ Strike Price
        -> Double   -- ^ Mirror Participation Rate
        -> Double   -- ^ Barrier
        -> Currency -- ^ Currency
        -> Contract -- ^ Underlying
        -> Contract -- ^ Twin Win Certificate
twinWin t s mp b c u = tracker t u `and` times mp (down_and_out b u (european Put t s c u))

asTracker :: Contract -> Maybe String
asTracker (When (At t) u@(One (Stk _))) =
  Just $ "Tracker Certificate (SVSP 1300)" ++ on u ++ ": maturity " ++ show t
asTracker _ = Nothing

asOutperf :: Contract -> Maybe String
asOutperf (And trk (Scale (Konst extra) o)) = do
  (t, u)            <- trackerOf trk
  (k, _, s, _, u')  <- euOpt o
  guard (isCall k && sameUnderlying u u')
  pure $ "Outperformance Certificate (SVSP 1310)" ++ on u
      ++ ": strike " ++ show s ++ ", participation " ++ show (extra + 1)
      ++ ", maturity " ++ show t
asOutperf _ = Nothing

asBonus :: Contract -> Maybe String
asBonus (And trk bp) = do
  (t, u)             <- trackerOf trk
  (">", u', inner)   <- comparedTo bp
  (k, _, s, _, u'')  <- euOpt inner
  guard (isPut k && sameUnderlying u u' && sameUnderlying u u'')
  pure $ "Bonus Certificate (SVSP 1320)" ++ on u
      ++ ": strike/bonus " ++ show s ++ ", down-and-out barrier, maturity " ++ show t
asBonus _ = Nothing

asBonusOutperf :: Contract -> Maybe String
asBonusOutperf (And (And trk (Scale (Konst extra) callOpt)) putBp) = do
  (t, u)              <- trackerOf trk
  (kc, _, sc, _, uc)  <- euOpt callOpt
  guard (isCall kc && sameUnderlying u uc)
  (">", up, inner)    <- comparedTo putBp
  (kp, _, sp, _, upi) <- euOpt inner
  guard (isPut kp && sameUnderlying u up && sameUnderlying u upi && abs (sc - sp) < 1e-9)
  pure $ "Bonus Outperformance Certificate (SVSP 1330)" ++ on u
      ++ ": strike " ++ show sc ++ ", participation " ++ show (extra + 1)
      ++ ", down-and-out barrier, maturity " ++ show t
asBonusOutperf _ = Nothing

asTwinWin :: Contract -> Maybe String
asTwinWin (And trk (Scale (Konst mp) bp)) = do
  (t, u)             <- trackerOf trk
  (">", u', inner)   <- comparedTo bp
  (k, _, s, _, u'')  <- euOpt inner
  guard (isPut k && sameUnderlying u u' && sameUnderlying u u'')
  pure $ "Twin Win Certificate (SVSP 1340)" ++ on u
      ++ ": strike " ++ show s ++ ", mirror participation " ++ show mp
      ++ ", down-and-out barrier, maturity " ++ show t
asTwinWin _ = Nothing

-- | The tracker leg (1:1 physical delivery of the underlying at maturity):
-- maturity and underlying.
trackerOf :: Contract -> Maybe (Time, Contract)
trackerOf (When (At t) u@(One (Stk _))) = Just (t, u)
trackerOf _ = Nothing

sameUnderlying :: Contract -> Contract -> Bool
sameUnderlying a b = assetOf a == assetOf b
