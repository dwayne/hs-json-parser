{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nix-utils = { url = "github:dwayne/nix-utils"; flake = false; };
    hs-parser = {
      url = "git+ssh://git@github.com/dwayne/hs-parser.git?rev=001b809ac9f4453bb432de416dfa8d80b17be978";
      flake = false;
    };
    json-test-suite = {
      url = "github:nst/JSONTestSuite";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, nix-utils, hs-parser, json-test-suite }:
    let
      lib = nixpkgs.lib;
      nixUtils = import nix-utils lib;
    in
    nixUtils.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        hsPkgs = pkgs.haskell.packages.ghc912.extend (final: prev: {
          hoogle = import ./nix/hoogle.nix {
            inherit (pkgs) haskell;
            inherit (prev) hoogle;
          };
          json-parser = final.callCabal2nix "json-parser" ./. {};
          parser = final.callCabal2nix "parser" hs-parser {};
        });

        doctest = import ./nix/doctest.nix {
          inherit (pkgs) haskell;
          inherit (hsPkgs) doctest;
        };
      in
      {
        devShells.default = hsPkgs.shellFor {
          name = "hs-json-parser";
          packages = p: [ p.json-parser ];
          withHoogle = true;

          nativeBuildInputs = [
            doctest
            pkgs.cabal-install
            pkgs.hlint
          ];

          JSON_TEST_SUITE = "${json-test-suite}/test_parsing";
        };
      }
    );
}
