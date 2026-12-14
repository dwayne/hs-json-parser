{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nix-utils-src = { url = "github:dwayne/nix-utils"; flake = false; };
    json-test-suite = {
      url = "github:nst/JSONTestSuite";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, nix-utils-src, json-test-suite }:
    let
      lib = nixpkgs.lib;
      nixUtils = import nix-utils-src lib;
    in
    nixUtils.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        hsPkgs = pkgs.haskell.packages.ghc912.extend (final: _: {
          json-parser = final.callCabal2nix "json-parser" ./. {};
        });
      in
      {
        devShells.default = hsPkgs.shellFor {
          name = "hs-json-parser";
          packages = p: [ p.json-parser ];
          withHoogle = true;

          nativeBuildInputs = [
            hsPkgs.doctest
            pkgs.cabal-install
            pkgs.hlint
          ];

          JSON_TEST_SUITE = "${json-test-suite}/test_parsing";
        };
      }
    );
}
