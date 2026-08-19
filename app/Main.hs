module Main where

import Contracts (Currency (..), Asset (..), Stock (..), one)
import Contracts.SSPA
  ( brc, bdc, rc, dc, ccrc, ccbrc
  , cpn, cpnBarrier, cpnTwinWin, cpnCoupon
  , tracker, outperf, bonus, bonusOutperf, twinWin
  , classify
  )
import Models (ModelChoice (..), priceWith, defaultMarket, runFutT)

main :: IO ()
main = do
  let onX = one (Stk X)
      products =
        [ brc 1 1000 100 80 CHF onX
        , bdc 1 80 100 CHF onX
        , rc  1 1000 0.05 1 100 CHF onX
        , dc  1 100 CHF onX
        , ccrc  1 1000 0.05 90 1 100 CHF onX
        , ccbrc 1 1000 0.05 90 100 70 CHF onX
        , cpn 1 1000 0.6 110 CHF onX
        , cpnBarrier 1 1000 1.0 100 140 0.5 100 CHF onX
        , cpnTwinWin 1 1000 1.0 100 60 1.0 CHF onX
        , cpnCoupon 1 1000 1.0 0.8 100 CHF onX
        , tracker 1 onX
        , outperf 1 100 1.5 CHF onX
        , bonus 1 100 80 CHF onX
        , bonusOutperf 1 100 1.5 80 CHF onX
        , twinWin 1 100 2.0 80 CHF onX
        ]

  putStrLn "=================== Swiss structured products (SVSP/SSPA) ==================="
  mapM_ (putStrLn . classify) products

  putStrLn ""
  putStrLn "=================== Pricing the BRC (Jarrow-Rudd lattice) ==================="
  let brcOnX = brc 1 1000 100 80 CHF onX
  print brcOnX
  v <- runFutT (priceWith (Cur CHF) JR defaultMarket brcOnX)
  putStrLn $ "Value: " ++ show v
