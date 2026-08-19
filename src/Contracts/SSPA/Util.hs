{-# LANGUAGE GADTs #-}  -- the matchers pattern-match the Obs GADT

-- | Shape-recognisers shared by classifiers across the SSPA product
-- categories. Nothing here is itself an SVSP product -- these are the
-- option/bond/barrier building blocks each category's constructors are
-- assembled from (see "Contracts.SSPA.CapitalProtection",
-- "Contracts.SSPA.YieldEnhancement", "Contracts.SSPA.Participation").
module Contracts.SSPA.Util
  ( euOpt, amOpt, zcbOf, comparedTo
  , up_and_in, up_and_out
  , isCall, isPut, assetOf, on
  ) where

import Prelude hiding (and, or)
import Contracts
import Derivatives (OptionKind (..))

{-# ANN module "HLint: ignore Use camelCase" #-}

-- | A European option: kind, maturity, strike, strike currency, underlying.
euOpt :: Contract -> Maybe (OptionKind, Time, Double, Currency, Contract)
euOpt (When (At t) (Or (And u (Give (Scale (Konst s) (One (Cur c))))) Zero)) = Just (Call, t, s, c, u)
euOpt (When (At t) (Or (And (Give u) (Scale (Konst s) (One (Cur c)))) Zero)) = Just (Put,  t, s, c, u)
euOpt _ = Nothing

-- | An American option: kind, exercise window, strike, currency, underlying.
amOpt :: Contract -> Maybe (OptionKind, Time, Time, Double, Currency, Contract)
amOpt (Anytime (Lift2 "(&&)" _ (After t1) (Before t2)) body) = case body of
  And u (Give (Scale (Konst s) (One (Cur c))))  -> Just (Call, t1, t2, s, c, u)
  And (Give u) (Scale (Konst s) (One (Cur c)))  -> Just (Put,  t1, t2, s, c, u)
  _                                             -> Nothing
amOpt _ = Nothing

-- | A zero-coupon bond (in CHF): maturity and nominal.
zcbOf :: Contract -> Maybe (Time, Double)
zcbOf (When (At t) (Scale (Konst n) (One (Cur CHF)))) = Just (t, n)
zcbOf _ = Nothing

-- | A barrier wrapper @when (value u \`cmp\` level) inner@: the comparison
-- symbol (\"<\" down-and-in \/ up-and-out, \">\" down-and-out \/ up-and-in),
-- the underlying, and the inner contract. The level itself sits inside a
-- Lift2 with existential argument types, so it cannot be recovered; only its
-- direction can.
comparedTo :: Contract -> Maybe (String, Contract, Contract)
comparedTo (When (Lift2 "(<)" _ (Value u) _) inner) = Just ("<", u, inner)
comparedTo (When (Lift2 "(>)" _ (Value u) _) inner) = Just (">", u, inner)
comparedTo _ = Nothing

-- | Up-and-In: active only once the underlying touches or breaches the upper
-- barrier. Symmetric to "Derivatives"' @down_and_in@\/@down_and_out@, but not
-- (yet) part of that library, so defined locally.
up_and_in :: Double -> Contract -> Contract -> Contract
up_and_in b u = when (value u %> konst b)

-- | Up-and-Out: active only while the underlying stays below the upper
-- barrier.
up_and_out :: Double -> Contract -> Contract -> Contract
up_and_out b u = when (value u %< konst b)

isCall, isPut :: OptionKind -> Bool
isCall Call = True
isCall Put  = False
isPut       = not . isCall

assetOf :: Contract -> Maybe Asset
assetOf (One a) = Just a
assetOf _       = Nothing

on :: Contract -> String
on u = maybe "" (\a -> " on " ++ show a) (assetOf u)
