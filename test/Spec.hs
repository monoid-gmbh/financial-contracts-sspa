-- | The classifiers round-trip the constructors: each product, once built,
-- classifies back to its SVSP code.
module Main where

import Contracts (Currency (..), Asset (..), Stock (..), one)
import Contracts.SSPA
  ( brc, bdc, rc, dc, ccrc, ccbrc
  , cpn, cpnBarrier, cpnTwinWin, cpnCoupon
  , tracker, outperf, bonus, bonusOutperf, twinWin
  , classify
  )
import Control.Monad (unless)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let onX = one (Stk X)
      cases =
        [ ("Barrier Reverse Convertible (SVSP 1230)",                            brc 1 1000 100 80 CHF onX)
        , ("Reverse Convertible (SVSP 1220)",                                    rc 1 1000 0.05 1 100 CHF onX)
        , ("Barrier Discount Certificate (SVSP 1210)",                          bdc 1 80 100 CHF onX)
        , ("Discount Certificate (SVSP 1200)",                                   dc 1 100 CHF onX)
        , ("Conditional Coupon Reverse Convertible (SVSP 1255)",               ccrc 1 1000 0.05 90 1 100 CHF onX)
        , ("Conditional Coupon Barrier Reverse Convertible (SVSP 1260)",      ccbrc 1 1000 0.05 90 100 70 CHF onX)
        , ("Capital Protection Note with Participation (SVSP 1100)",             cpn 1 1000 0.6 110 CHF onX)
        , ("Capital Protection Note with Barrier (SVSP 1130)",           cpnBarrier 1 1000 1.0 100 140 0.5 100 CHF onX)
        , ("Capital Protection Note with Twin Win (SVSP 1135)",          cpnTwinWin 1 1000 1.0 100 60 1.0 CHF onX)
        , ("Capital Protection Note with Coupon (SVSP 1140)",             cpnCoupon 1 1000 1.0 0.8 100 CHF onX)
        , ("Tracker Certificate (SVSP 1300)",                                tracker 1 onX)
        , ("Outperformance Certificate (SVSP 1310)",                         outperf 1 100 1.5 CHF onX)
        , ("Bonus Certificate (SVSP 1320)",                                     bonus 1 100 80 CHF onX)
        , ("Bonus Outperformance Certificate (SVSP 1330)",                bonusOutperf 1 100 1.5 80 CHF onX)
        , ("Twin Win Certificate (SVSP 1340)",                                twinWin 1 100 2.0 80 CHF onX)
        ]
  oks <- mapM check cases
  unless (and oks) exitFailure
  putStrLn $ "PASS classify: " ++ show (length cases) ++ " products, 0 misclassified"
  where
    check (expected, con) = do
      let got = classify con
          ok  = expected `isInfixOf` got
      putStrLn $ (if ok then "PASS " else "FAIL ") ++ got
      pure ok
