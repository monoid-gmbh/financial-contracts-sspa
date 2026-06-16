module Main where

import Contracts (Currency (..), Asset (..), Stock (..), one)
import Contracts.SSPA (brc, bdc, rc, dc, cpn, tracker, classify)
import Models (ModelChoice (..), priceWith, defaultMarket, runFutT)

main :: IO ()
main = do
  let onX = one (Stk X)
      products =
        [ brc 1 1000 100 80 CHF onX
        , bdc 1 80 100 CHF onX
        , rc  1 1000 0.05 1 100 CHF onX
        , dc  1 100 CHF onX
        , cpn 1 1000 0.6 110 CHF onX
        , tracker 1 onX
        ]

  putStrLn "=================== Swiss structured products (SVSP/SSPA) ==================="
  mapM_ (putStrLn . classify) products

  putStrLn ""
  putStrLn "=================== Pricing the BRC (Jarrow-Rudd lattice) ==================="
  let brcOnX = brc 1 1000 100 80 CHF onX
  print brcOnX
  v <- runFutT (priceWith (Cur CHF) JR defaultMarket brcOnX)
  putStrLn $ "Value: " ++ show v
