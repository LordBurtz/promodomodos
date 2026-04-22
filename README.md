# promodomodos
## rewrite of [promodomo](https://github.com/LordBurtz/promodomo) because why not

Self-check tests for the LMU PLAI Haskell exercise sheets (u02–u13).

Fill in the stubs in `src/Uxx/Student.hs` and run the tests.

## Run all tests

```sh
cabal test all
```

## Run a single sheet

```sh
cabal test -v0 u05
```

Replace `u05` with any of `u02`…`u13`.

## Streaming output

```sh
cabal test u05 --test-show-details=streaming
```

## Per-sheet pass/total summary

```sh
./scripts/test-summary.sh
```

Runs every suite

## Think my tests are wrong?

In the offending test file exchange the import from `U02.Student` to `U02.Solution`
```hs
import qualified U02.Student as S
-- to
import qualified U02.Solution as S
```

[![GitHub CI](https://github.com/LordBurtz/promodomodos/workflows/tests/badge.svg)](https://github.com/LordBurtz/promodomodos/actions)
