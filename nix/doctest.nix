# doctest, overridden to 0.25.0.2 so that `make doctest` works.
#
# Why it is needed:
#
#   nixpkgs has doctest 0.25.0, which fails with "unrecognized option
#   `--interactive'" when cabal passes its arguments in a response file.
#
# When to remove it:
#
#   When nixpkgs has doctest >= 0.25.0.2. Check, without this override, with:
#
#     doctest --version
#
# See https://github.com/sol/doctest/issues/487.
{ haskell, doctest }:

haskell.lib.compose.overrideCabal (_: {
  version = "0.25.0.2";
  sha256 = "04q0jbphzfzd75w5wzakh7mija968w9mab30h7vpm61jb3rq64z6";
}) doctest
