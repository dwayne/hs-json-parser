# Hoogle, patched so that links to GHC's bundled packages (base, containers,
# etc.) work in the docs served by `hoogle server --local`.
#
# Why it is needed:
#
#   GHC registers the docs of its bundled packages using paths that start with
#   ${pkgroot}. Cabal < 3.18 doesn't expand that variable when it runs Haddock,
#   so the generated HTML contains broken links of the form:
#
#     ${pkgroot}/../../../../<hash>-ghc-<version>-doc/share/doc/...
#
#   ${pkgroot}/../../../../ is /nix/store/, so we make the server rewrite it, as
#   it already does for file:// links.
#
# When to remove it:
#
#   When the GHC in use bundles Cabal >= 3.18. Check with:
#
#     ghc-pkg list Cabal
#
#   The version of cabal-install doesn't matter, since nixpkgs builds packages
#   with the Cabal library that is bundled with GHC.
#
# See https://github.com/haskell/cabal/pull/11218.
{ haskell, hoogle }:

haskell.lib.compose.overrideCabal (old: {
  postPatch = (old.postPatch or "") + ''
    substituteInPlace src/Action/Server.hs --replace-fail \
      'replace "file://" "/file/" src' \
      'replace "''${pkgroot}/../../../../" "/file/nix/store/" (replace "file://" "/file/" src)'
  '';
}) hoogle
