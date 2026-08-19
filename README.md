# financial-contracts-sspa

Swiss structured products — the [SVSP / SSPA Swiss Derivative Map](https://sspa.ch/en/lab/) —
built on the [`financial-contracts`](https://github.com/yveshauser/financial_contracts) DSL.

The core library provides the contract combinators (`Contracts`), the generic
option building blocks (`Derivatives`: european/american options, barriers,
zero-coupon bonds, LEPO) and the Futhark-accelerated pricing models (`Models`).
This package adds:

* **product constructors** for the structured products, one module per SVSP
  category — mirroring the directory layout of the reference
  [`daml-sspa`](https://github.com/yveshauser/daml-sspa) project:
  * `Contracts.SSPA.CapitalProtection` (11xx): Capital Protection Note with
    Participation (1100), with Barrier (1130), with Twin Win (1135), with
    Coupon (1140);
  * `Contracts.SSPA.YieldEnhancement` (12xx): Discount Certificate (1200),
    Barrier Discount Certificate (1210), Reverse Convertible (1220), Barrier
    Reverse Convertible (1230), Conditional Coupon Reverse Convertible (1255),
    Conditional Coupon Barrier Reverse Convertible (1260);
  * `Contracts.SSPA.Participation` (13xx): Tracker Certificate (1300),
    Outperformance Certificate (1310), Bonus Certificate (1320), Bonus
    Outperformance Certificate (1330), Twin Win Certificate (1340).

  `Contracts.SSPA.Util` holds the shape-recognisers shared by their
  classifiers (European/American option shapes, zero-coupon bonds, barrier
  wrappers) — no SVSP product itself, just their building blocks.
  `Contracts.SSPA` re-exports every constructor and ties the category
  classifiers together into `classify`.

  The rest of the Swiss Derivative Map — Leverage (2xxx) and the 14xx
  additional-credit-risk wrappers — needs primitives (NAV factors, schedules,
  credit events) this DSL doesn't have, so isn't attempted;
* **`classify`**, the inverse: it recognises a contract's product type from its
  structure and returns a textual description.

A product built here can be priced by any of the core models, since it is just a
`Contract`:

~~~ haskell
import Contracts (Currency (..), Asset (..), Stock (..), one)
import Contracts.SSPA (brc, classify)
import Models (priceWith, defaultMarket, ModelChoice (..), runFutT)

let p = brc 1 1000 100 80 CHF (one (Stk X))
classify p                                   -- "Barrier Reverse Convertible (SVSP 1230) ..."
runFutT (priceWith (Cur CHF) JR defaultMarket p)
~~~

## Build

The core library is a flake dependency: `flake.nix` takes
`yveshauser/financial_contracts` as an input and uses its
`packages.<system>.default` — a Nix-built `financial-contracts` library
(the core flake handles the Futhark codegen, so no futhark/futhask toolchain is
needed here). The dev shell provides a GHC with `financial-contracts` registered,
so `cabal` builds only this package against it.

~~~ bash
nix develop
cabal build
cabal run sspa-demo
cabal test
~~~

To move to a newer core revision: `nix flake update financial-contracts`.

