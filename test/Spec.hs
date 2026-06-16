-- | The classifiers round-trip the constructors: each product, once built,
-- classifies back to its SVSP code.
module Main where

import Contracts (Currency (..), Asset (..), Stock (..), one)
import Contracts.SSPA (brc, bdc, rc, dc, cpn, tracker, classify)
import Control.Monad (unless)
import Data.List (isInfixOf)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let onX = one (Stk X)
      cases =
        [ ("Barrier Reverse Convertible (SVSP 1230)",                brc 1 1000 100 80 CHF onX)
        , ("Reverse Convertible (SVSP 1220)",                        rc 1 1000 0.05 1 100 CHF onX)
        , ("Barrier Discount Certificate (SVSP 1210)",              bdc 1 80 100 CHF onX)
        , ("Discount Certificate (SVSP 1200)",                       dc 1 100 CHF onX)
        , ("Capital Protection Note with Participation (SVSP 1100)", cpn 1 1000 0.6 110 CHF onX)
        , ("Tracker Certificate (SVSP 1300)",                        tracker 1 onX)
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
