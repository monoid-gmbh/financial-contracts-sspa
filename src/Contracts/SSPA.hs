{-# LANGUAGE GADTs #-}  -- the classifiers pattern-match the Obs GADT

-- | Swiss structured products (the SVSP / SSPA Swiss Derivative Map,
-- https://sspa.ch/en/lab/), built on the @financial-contracts@ DSL.
--
-- Constructors assemble each product from the generic combinators in
-- "Contracts" and "Derivatives"; 'classify' is their inverse, recognising a
-- contract's product type from its structure.
module Contracts.SSPA
  ( -- * Yield Enhancement (12xx)
    dc, bdc, rc, brc
    -- * Capital Protection (11xx)
  , cpn
    -- * Participation (13xx)
  , tracker
    -- * Classification
  , classify
  ) where

import Prelude hiding (and, or)
import Contracts
import Derivatives (OptionKind (..), european, lepo, zcb, down_and_in, down_and_out)
import Control.Monad (guard)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)

{-# ANN module "HLint: ignore Use camelCase" #-}

-- 12: Yield Enhancement Products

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

-- 11: Capital Protection Products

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

-- 13: Participation Products

-- | Tracker Certificate (1300): 1:1 participation, the underlying delivered at
-- maturity.
tracker :: Time     -- ^ Maturity
        -> Contract -- ^ Underlying
        -> Contract -- ^ Tracker Certificate
tracker t u = when (at t) u

-- Classification (the inverse of the constructors above): recognise the SVSP /
-- SSPA shapes of the Swiss Derivative Map and describe them. Only products that
-- can be built here are recognised; others (most of leverage 2xxx, the rest of
-- participation 13xx, ...) would be added the same way, alongside their
-- constructors.

-- | A best-effort textual description of a contract's product type.
classify :: Contract -> String
classify con = fromMaybe (generic con) (asum (map ($ con) recognisers))
  where
    recognisers =
      [ asBRC, asRC, asBDC, asDC, asCPN, asZCB, asTracker
      , asLEPO, asEuropean, asAmerican, asZero ]

-- * Shape recognisers (each returns a description when the shape matches)

asZero :: Contract -> Maybe String
asZero Zero = Just "Zero (the empty contract)"
asZero _    = Nothing

asEuropean :: Contract -> Maybe String
asEuropean c = do
  (k, t, s, _, u) <- euOpt c
  pure $ "European " ++ show k ++ " option" ++ on u
      ++ ": strike " ++ show s ++ ", maturity " ++ show t

asAmerican :: Contract -> Maybe String
asAmerican c = do
  (k, t1, t2, s, _, u) <- amOpt c
  pure $ "American " ++ show k ++ " option" ++ on u
      ++ ": strike " ++ show s ++ ", exercise (" ++ show t1 ++ ", " ++ show t2 ++ ")"

asLEPO :: Contract -> Maybe String
asLEPO c = do
  (k, t, s, _, u) <- euOpt c
  guard (isCall k && abs (s - 0.01) < 1e-9)
  pure $ "Low Exercise Price Option (LEPO)" ++ on u ++ ": maturity " ++ show t

asZCB :: Contract -> Maybe String
asZCB c = do
  (t, n) <- zcbOf c
  pure $ "Zero-Coupon Bond: nominal " ++ show n ++ ", maturity " ++ show t

asTracker :: Contract -> Maybe String
asTracker (When (At t) u@(One (Stk _))) =
  Just $ "Tracker Certificate (SVSP 1300)" ++ on u ++ ": maturity " ++ show t
asTracker _ = Nothing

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

asCPN :: Contract -> Maybe String
asCPN (And bond (Scale (Konst part) o)) = do
  (t, n)          <- zcbOf bond
  (k, _, s, _, u) <- euOpt o
  guard (isCall k)
  pure $ "Capital Protection Note with Participation (SVSP 1100)" ++ on u
      ++ ": nominal " ++ show n ++ ", strike " ++ show s
      ++ ", participation " ++ show part ++ ", maturity " ++ show t
asCPN _ = Nothing

-- * Building-block matchers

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

-- | A discount certificate (LEPO long, short call): maturity, cap, currency, underlying.
dcOf :: Contract -> Maybe (Time, Double, Currency, Contract)
dcOf (And l (Give o)) = do
  (k0, t, lepoS, _, u) <- euOpt l
  guard (isCall k0 && abs (lepoS - 0.01) < 1e-9)  -- the LEPO leg
  (k, _, s, c, _)      <- euOpt o
  guard (isCall k)
  pure (t, s, c, u)
dcOf _ = Nothing

-- | A barrier wrapper @when (value u `cmp` level) inner@: the comparison symbol
-- (\"<\" down-and-in, \">\" down-and-out), the underlying, and the inner
-- contract. The level itself sits inside a Lift2 with existential argument
-- types, so it cannot be recovered; only its direction can.
comparedTo :: Contract -> Maybe (String, Contract, Contract)
comparedTo (When (Lift2 "(<)" _ (Value u) _) inner) = Just ("<", u, inner)
comparedTo (When (Lift2 "(>)" _ (Value u) _) inner) = Just (">", u, inner)
comparedTo _ = Nothing

isCall, isPut :: OptionKind -> Bool
isCall Call = True
isCall Put  = False
isPut       = not . isCall

assetOf :: Contract -> Maybe Asset
assetOf (One a) = Just a
assetOf _       = Nothing

on :: Contract -> String
on u = maybe "" (\a -> " on " ++ show a) (assetOf u)

generic :: Contract -> String
generic c = "unrecognised product (top-level: " ++ label ++ ")"
  where label = case renderContract c of l:_ -> l; [] -> "?"
