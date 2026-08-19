{-# LANGUAGE GADTs #-}  -- asCPNCoupon pattern-matches the Obs GADT

-- | SVSP \/ SSPA Capital Protection products (11xx).
module Contracts.SSPA.CapitalProtection
  ( -- * Constructors
    cpn, cpnBarrier, cpnTwinWin, cpnCoupon
    -- * Classification
  , asCPN, asCPNBarrier, asCPNTwinWin, asCPNCoupon
  ) where

import Prelude hiding (and, or)
import Contracts
import Contracts.SSPA.Util
import Derivatives (OptionKind (..), european, zcb, cur, down_and_out)
import Control.Monad (guard)

-- | Capital Protection Note with Participation (1100): a protected nominal (a
-- zero-coupon bond) plus upside participation through a call.
cpn :: Time     -- ^ Maturity
    -> Double   -- ^ Nominal
    -> Double   -- ^ Participation
    -> Double   -- ^ Strike Price
    -> Currency -- ^ Currency
    -> Contract -- ^ Underlying
    -> Contract -- ^ Capital Protection Note
cpn t n part s c u = zcb t n `and` times part (european Call t s c u)

-- | Capital Protection Note with Barrier (1130): a protected nominal (a
-- fraction of the nominal, at 'prot') plus upside participation through an
-- up-and-out call struck at 's', knocked out once the underlying touches or
-- breaches the upper barrier 'b'. If knocked out, a fixed cash 'rebate' is
-- paid instead.
cpnBarrier :: Time     -- ^ Maturity
           -> Double   -- ^ Nominal
           -> Double   -- ^ Protection level (fraction of nominal)
           -> Double   -- ^ Strike Price
           -> Double   -- ^ Upper Barrier
           -> Double   -- ^ Participation (while the barrier is not breached)
           -> Double   -- ^ Rebate paid if the barrier is breached, in currency units
           -> Currency -- ^ Currency
           -> Contract -- ^ Underlying
           -> Contract -- ^ Capital Protection Note with Barrier
cpnBarrier t n prot s b part rebate c u =
  zcb t (prot*n)
    `and` times part (up_and_out b u (european Call t s c u))
    `and` times rebate (up_and_in b u (cur c))

-- | Capital Protection Note with Twin Win (1135): a protected nominal plus
-- upside participation through a call struck at 's', and (while a lower
-- barrier 'b' is not breached) an equal participation in the underlying's
-- fall below 's', converting moderate declines into gains as well.
cpnTwinWin :: Time     -- ^ Maturity
           -> Double   -- ^ Nominal
           -> Double   -- ^ Protection level (fraction of nominal)
           -> Double   -- ^ Strike Price
           -> Double   -- ^ Lower Barrier
           -> Double   -- ^ Participation
           -> Currency -- ^ Currency
           -> Contract -- ^ Underlying
           -> Contract -- ^ Capital Protection Note with Twin Win
cpnTwinWin t n prot s b part c u =
  zcb t (prot*n)
    `and` times part (european Call t s c u)
    `and` times part (down_and_out b u (european Put t s c u))

-- | Capital Protection Note with Coupon (1140): a protected nominal plus a
-- floored-performance coupon against reference level 's', paid at maturity.
--
-- Simplification: this DSL has no periodic schedule, so the Daml original's
-- per-period coupon accrual collapses into a single coupon over the whole
-- life, proportional to @(spot\/s - 1)@ and floored at zero.
cpnCoupon :: Time     -- ^ Maturity
          -> Double   -- ^ Nominal
          -> Double   -- ^ Protection level (fraction of nominal)
          -> Double   -- ^ Participation in the coupon
          -> Double   -- ^ Reference level
          -> Currency -- ^ Currency
          -> Contract -- ^ Underlying
          -> Contract -- ^ Capital Protection Note with Coupon
cpnCoupon t n prot part s c u =
  zcb t (prot*n)
    `and` when (at t) (cond (value u %> konst s) coupon zero)
  where
    coupon = scale (lift "perf" (\v -> part*n*(v-s)/s) (value u)) (cur c)

asCPN :: Contract -> Maybe String
asCPN (And bond (Scale (Konst part) o)) = do
  (t, n)          <- zcbOf bond
  (k, _, s, _, u) <- euOpt o
  guard (isCall k)
  pure $ "Capital Protection Note with Participation (SVSP 1100)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", participation " ++ show part ++ ", maturity " ++ show t
asCPN _ = Nothing

asCPNBarrier :: Contract -> Maybe String
asCPNBarrier (And (And bond (Scale (Konst part) callLeg)) (Scale (Konst rebate) rebateLeg)) = do
  (t, n)          <- zcbOf bond
  ("<", u, opt)   <- comparedTo callLeg           -- up-and-out call
  (k, _, s, _, _) <- euOpt opt
  guard (isCall k)
  (">", _, One (Cur _)) <- comparedTo rebateLeg   -- up-and-in cash rebate
  pure $ "Capital Protection Note with Barrier (SVSP 1130)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", participation " ++ show part ++ ", rebate " ++ show rebate
      ++ ", maturity " ++ show t
asCPNBarrier _ = Nothing

asCPNTwinWin :: Contract -> Maybe String
asCPNTwinWin (And (And bond (Scale (Konst part1) callLeg)) (Scale (Konst part2) putLeg)) = do
  (t, n)             <- zcbOf bond
  (kc, _, s, _, u)   <- euOpt callLeg
  guard (isCall kc)
  (">", _, putInner) <- comparedTo putLeg         -- down-and-out put
  (kp, _, s2, _, _)  <- euOpt putInner
  guard (isPut kp && abs (s - s2) < 1e-9 && abs (part1 - part2) < 1e-9)
  pure $ "Capital Protection Note with Twin Win (SVSP 1135)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", participation " ++ show part1 ++ ", maturity " ++ show t
asCPNTwinWin _ = Nothing

asCPNCoupon :: Contract -> Maybe String
asCPNCoupon (And bond (When (At t) (Cond (Lift2 "(>)" _ (Value u) _) _ Zero))) = do
  (_, n) <- zcbOf bond
  pure $ "Capital Protection Note with Coupon (SVSP 1140)" ++ on u
      ++ ": nominal " ++ show n ++ ", maturity " ++ show t
asCPNCoupon _ = Nothing
