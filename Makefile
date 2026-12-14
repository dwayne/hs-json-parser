.PHONY: hoogle lint test doctest docs docs-open

hoogle:
	hoogle server --local --port=4000

lint:
	hlint src tests

test:
	cabal test

doctest:
	cabal repl --with-compiler=doctest

docs:
	cabal haddock

docs-open:
	cabal haddock --open
