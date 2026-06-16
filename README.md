# financial-contracts-sspa

Swiss structured products — the [SVSP / SSPA Swiss Derivative Map](https://sspa.ch/en/lab/) —
built on the [`financial-contracts`](https://github.com/yveshauser/financial_contracts) DSL.

The core library provides the contract combinators (`Contracts`), the generic
option building blocks (`Derivatives`: european/american options, barriers,
zero-coupon bonds, LEPO) and the Futhark-accelerated pricing models (`Models`).
This package adds:

* **product constructors** for the structured products, by SVSP category —
  Yield Enhancement (Discount Certificate 1200, Barrier Discount 1210, Reverse
  Convertible 1220, Barrier Reverse Convertible 1230), Capital Protection
  (1100) and Participation (Tracker 1300);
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

