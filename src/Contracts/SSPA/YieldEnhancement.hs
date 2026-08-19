{-# LANGUAGE GADTs #-}  -- condCouponOf pattern-matches the Obs GADT

-- | SVSP \/ SSPA Yield Enhancement products (12xx).
module Contracts.SSPA.YieldEnhancement
  ( -- * Constructors
    dc, bdc, rc, brc, ccrc, ccbrc
    -- * Classification
  , asDC, asBDC, asRC, asBRC, asCCRC, asCCBRC
  ) where

import Prelude hiding (and, or)
import Contracts
import Contracts.SSPA.Util
import Derivatives (OptionKind (..), european, lepo, zcb, cur, down_and_in, down_and_out)
import Control.Monad (guard)

{-# ANN module "HLint: ignore Use camelCase" #-}

-- | Discount Certificate (1200)
dc :: Time     -- ^ Maturity
   -> Double   -- ^ Strike Price
   -> Currency -- ^ Currency
   -> Contract -- ^ Underlying
   -> Contract -- ^ Discount Certificate Contract
dc t s c u = l `and` short o
  where
    l = lepo t c u
    o = european Call t s c u

-- | Barrier Discount Certificate (1210)
bdc :: Time    -- ^ Maturity
   -> Double   -- ^ Barrier
   -> Double   -- ^ Strike Price
   -> Currency -- ^ Currency
   -> Contract -- ^ Underlying
   -> Contract -- ^ Barrier Discount Certificate Contract
bdc t b s c u = dc t s c u `and` o
  where
    o = down_and_out b u $ european Put t s c u

-- | Reverse Convertible (1220)
rc :: Time     -- ^ Maturity
   -> Double   -- ^ Nominal
   -> Double   -- ^ Coupon
   -> Double   -- ^ Ratio
   -> Double   -- ^ Strike Price
   -> Currency -- ^ Currency
   -> Contract -- ^ Underlying
   -> Contract -- ^ Reverse Convertible Contract
rc t n p r s c u = z `and` times r (short o)
  where
    z = zcb t $ (1+p)*n
    o = european Put t s c u

-- | Barrier Reverse Convertible (1230)
brc :: Time       -- ^ Maturity
    -> Double     -- ^ Nominal
    -> Double     -- ^ Strike Price
    -> Double     -- ^ Barrier
    -> Currency   -- ^ Currency
    -> Contract   -- ^ Underlying
    -> Contract   -- ^ Barrier Reverse Convertible Contract
brc t n s b c u = z `and` short o
  where
    z = zcb t n
    o = down_and_in b u $ european Put t s c u

-- | Conditional Coupon Reverse Convertible (1255): principal-protected
-- nominal, a coupon paid only if the underlying is at or above
-- 'couponBarrier' at maturity (\"coupon at risk\"), and an unconditional
-- short put below 'strike' -- as 'rc', but with the coupon put at risk.
--
-- Simplification: this DSL has no periodic schedule, so the Daml original's
-- per-period coupon-at-risk observations collapse into a single observation
-- at maturity, and its autocall feature (early redemption at par plus coupon
-- once the underlying trades above a call barrier) is dropped entirely.
ccrc :: Time     -- ^ Maturity
     -> Double   -- ^ Nominal
     -> Double   -- ^ Coupon (fraction of nominal, paid only if at\/above the coupon barrier)
     -> Double   -- ^ Coupon Barrier
     -> Double   -- ^ Ratio
     -> Double   -- ^ Strike Price
     -> Currency -- ^ Currency
     -> Contract -- ^ Underlying
     -> Contract -- ^ Conditional Coupon Reverse Convertible Contract
ccrc t n p cb r s c u =
  zcb t n
    `and` when (at t) (cond (value u %>= konst cb) (times (p*n) (cur c)) zero)
    `and` times r (short o)
  where
    o = european Put t s c u

-- | Conditional Coupon Barrier Reverse Convertible (1260): as 'ccrc', but the
-- short put only knocks in if the underlying touches or breaches
-- 'finalBarrier' (set below the strike) -- as 'brc' relates to 'rc'.
ccbrc :: Time     -- ^ Maturity
      -> Double   -- ^ Nominal
      -> Double   -- ^ Coupon (fraction of nominal, paid only if at\/above the coupon barrier)
      -> Double   -- ^ Coupon Barrier
      -> Double   -- ^ Strike Price
      -> Double   -- ^ Final (down-and-in) Barrier, below the strike
      -> Currency -- ^ Currency
      -> Contract -- ^ Underlying
      -> Contract -- ^ Conditional Coupon Barrier Reverse Convertible Contract
ccbrc t n p cb s fb c u =
  zcb t n
    `and` when (at t) (cond (value u %>= konst cb) (times (p*n) (cur c)) zero)
    `and` short o
  where
    o = down_and_in fb u $ european Put t s c u

asDC :: Contract -> Maybe String
asDC c = do
  (t, s, _, u) <- dcOf c
  pure $ "Discount Certificate (SVSP 1200)" ++ on u
      ++ ": cap " ++ show s ++ ", maturity " ++ show t

asBDC :: Contract -> Maybe String
asBDC (And d o) = do
  (t, s, _, u)  <- dcOf d
  (">", _, _)   <- comparedTo o   -- down-and-out put
  pure $ "Barrier Discount Certificate (SVSP 1210)" ++ on u
      ++ ": cap " ++ show s ++ ", down-and-out barrier, maturity " ++ show t
asBDC _ = Nothing

asRC :: Contract -> Maybe String
asRC (And bond (Scale (Konst r) (Give o))) = do
  (t, n)         <- zcbOf bond
  (k, _, s, _, u) <- euOpt o
  guard (isPut k)
  pure $ "Reverse Convertible (SVSP 1220)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", ratio " ++ show r ++ ", maturity " ++ show t
asRC _ = Nothing

asBRC :: Contract -> Maybe String
asBRC (And bond (Give bp)) = do
  (t, n)         <- zcbOf bond
  ("<", u, inner) <- comparedTo bp           -- short a down-and-in put
  (k, _, s, _, _) <- euOpt inner
  guard (isPut k)
  pure $ "Barrier Reverse Convertible (SVSP 1230)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", down-and-in barrier, maturity " ++ show t
asBRC _ = Nothing

asCCRC :: Contract -> Maybe String
asCCRC (And (And bond coupon) (Scale (Konst r) (Give o))) = do
  (t, n)          <- zcbOf bond
  amt             <- condCouponOf t coupon
  (k, _, s, _, u) <- euOpt o
  guard (isPut k)
  pure $ "Conditional Coupon Reverse Convertible (SVSP 1255)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", coupon " ++ show amt ++ " at risk (paid only above the coupon barrier)"
      ++ ", ratio " ++ show r ++ ", maturity " ++ show t
asCCRC _ = Nothing

asCCBRC :: Contract -> Maybe String
asCCBRC (And (And bond coupon) (Give bp)) = do
  (t, n)          <- zcbOf bond
  amt             <- condCouponOf t coupon
  ("<", u, inner) <- comparedTo bp
  (k, _, s, _, _) <- euOpt inner
  guard (isPut k)
  pure $ "Conditional Coupon Barrier Reverse Convertible (SVSP 1260)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", coupon " ++ show amt ++ " at risk (paid only above the coupon barrier)"
      ++ ", down-and-in barrier, maturity " ++ show t
asCCBRC _ = Nothing

-- | A discount certificate (LEPO long, short call): maturity, cap, currency, underlying.
dcOf :: Contract -> Maybe (Time, Double, Currency, Contract)
dcOf (And l (Give o)) = do
  (k0, t, lepoS, _, u) <- euOpt l
  guard (isCall k0 && abs (lepoS - 0.01) < 1e-9)  -- the LEPO leg
  (k, _, s, c, _)      <- euOpt o
  guard (isCall k)
  pure (t, s, c, u)
dcOf _ = Nothing

-- | A conditional coupon @when (at t) (cond (value u >= cb) (times amt cur) zero)@:
-- the (already nominal-scaled) coupon amount. The coupon barrier @cb@ itself
-- sits inside a 'Lift2' with an existential argument type (like the barrier
-- level in 'comparedTo'), so it cannot be recovered; only its presence can.
condCouponOf :: Time -> Contract -> Maybe Double
condCouponOf t (When (At t') (Cond (Lift2 "(>=)" _ (Value _) _) (Scale (Konst amt) (One (Cur _))) Zero))
  | t == t' = Just amt
condCouponOf _ _ = Nothing
