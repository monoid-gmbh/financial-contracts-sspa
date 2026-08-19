-- | Swiss structured products (the SVSP / SSPA Swiss Derivative Map,
-- https://sspa.ch/en/lab/), built on the @financial-contracts@ DSL.
--
-- Each SVSP product category lives in its own module, mirroring the
-- reference @daml-sspa@ project's directory layout:
--
--   * "Contracts.SSPA.CapitalProtection" -- 11xx
--   * "Contracts.SSPA.YieldEnhancement"  -- 12xx
--   * "Contracts.SSPA.Participation"     -- 13xx
--
-- This module re-exports their constructors and ties their classifiers
-- together into 'classify', the inverse of the constructors: recognising a
-- contract's product type from its structure. Only products that can be
-- built here are recognised; the rest of the Swiss Derivative Map (Leverage
-- 2xxx, and the 14xx additional-credit-risk wrappers) needs primitives (NAV
-- factors, schedules, credit events) this DSL doesn't have, so isn't
-- attempted.
module Contracts.SSPA
  ( -- * Yield Enhancement (12xx)
    dc, bdc, rc, brc, ccrc, ccbrc
    -- * Capital Protection (11xx)
  , cpn, cpnBarrier, cpnTwinWin, cpnCoupon
    -- * Participation (13xx)
  , tracker, outperf, bonus, bonusOutperf, twinWin
    -- * Classification
  , classify
  ) where

import Prelude hiding (and, or)
import Contracts
import Contracts.SSPA.CapitalProtection
import Contracts.SSPA.YieldEnhancement
import Contracts.SSPA.Participation
import Contracts.SSPA.Util (euOpt, amOpt, zcbOf, isCall, on)
import Control.Monad (guard)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)

-- | A best-effort textual description of a contract's product type.
classify :: Contract -> String
classify con = fromMaybe (generic con) (asum (map ($ con) recognisers))
  where
    recognisers =
      [ asCCBRC, asCCRC, asBRC, asRC, asBDC, asDC
      , asCPNBarrier, asCPNTwinWin, asCPNCoupon, asCPN
      , asBonusOutperf, asOutperf, asBonus, asTwinWin, asTracker
      , asZCB, asLEPO, asEuropean, asAmerican, asZero
      ]

-- * Generic shape recognisers (not tied to a specific SVSP product)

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

generic :: Contract -> String
generic c = "unrecognised product (top-level: " ++ label ++ ")"
  where label = case renderContract c of l:_ -> l; [] -> "?"
