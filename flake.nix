{
  description = "financial-contracts-sspa - Swiss structured products on the financial-contracts DSL";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

    # The core library as a flake dependency: it exposes its library as a
    # package output (packages.<system>.default), built by Nix — so we just
    # depend on it, no source checkout or Futhark toolchain needed here.
    financial-contracts = {
      url = "github:yveshauser/financial_contracts";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, financial-contracts }:
    let
      forAllSystems = nixpkgs.lib.genAttrs [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
    in
    {
      devShells = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hsPkgs = pkgs.haskellPackages;
          core = financial-contracts.packages.${system}.default;
          # a GHC with the core library (and its deps) registered, so cabal
          # finds `financial-contracts` as an installed dependency
          ghc = hsPkgs.ghcWithPackages (_: [ core ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              ghc
              hsPkgs.cabal-install
              hsPkgs.haskell-language-server
            ];

            shellHook = ''
              echo "financial-contracts-sspa dev shell"
              echo "  core:  financial-contracts (Nix package, pinned from GitHub)"
              echo "  GHC:   $(ghc --numeric-version)"
              echo
              echo "Build with: cabal build   (run:  cabal run sspa-demo)"
            '';
          };
        });
    };
}
