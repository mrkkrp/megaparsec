# Hacking

* [Building and testing](#building-and-testing)
* [Formatting](#formatting)
* [Benchmarks](#benchmarks)
* [Regenerating the Unicode tables](#regenerating-the-unicode-tables)
* [Releasing a new version](#releasing-a-new-version)

This document tries to describe everything you need to know to
develop/maintain Megaparsec.

## Building and testing

The repository is a `cabal` project with a single package, `megaparsec`,
which has a test suite and a benchmark. To build everything and run the
tests:

```console
$ cabal build all
$ cabal test all
```

## Formatting

CI checks that Haskell files are formatted with [Tilia][tilia] and the Cabal
file with [`cabal-gild`][cabal-gild] 1.8.4.2, that `tested-with` lists
exactly the GHC versions that CI builds with, and that `cabal check` reports
no warnings. To run the same checks locally:

```console
$ tilia check --check-ast --check-idempotence --must-not-decline
$ cabal-gild --mode check megaparsec.cabal
$ cabal check --ignore=missing-upper-bounds --ignore=option-o2
```

[tilia]: https://github.com/mrkkrp/tilia
[cabal-gild]: https://github.com/tfausak/cabal-gild

## Benchmarks

The benchmarks are built with [Lynceus][lynceus] and measure both
allocations and the instructions retired in user space. Both metrics are
reproducible and much more reliable than measuring time. The current record
is kept in `bench/bench.record` and checked like a golden test. The whole
run takes about a second:

```console
$ cabal bench
```

A run fails where a benchmark allocates or retires 0.5% more or less than
the record says, or where all the benchmarks of a group together do 0.05%
more or less. If the change is intended, write the record again and review
the change to it like any other:

```console
$ LYNCEUS_ACCEPT=1 cabal bench
```

[lynceus]: https://github.com/mrkkrp/lynceus

## Regenerating the Unicode tables

`Text.Megaparsec.Unicode.Tables` holds the character width data that decides
how many columns a character takes up in a parse error, and it is generated
from the Unicode Character Database. Do not edit it by hand. To move to a
newer version of the standard, run the following from the root of the repo
and commit the result along with a changelog entry:

```console
$ runghc script/GenUnicodeTables.hs 17.0.0 > Text/Megaparsec/Unicode/Tables.hs
```

The script needs `curl` and downloads the two files it needs from
`unicode.org`, caching them in the working directory as `ucd-*.txt`. If you
already have a copy of the UCD, point the script at it instead with
`--ucd-dir DIR`; the directory should contain `EastAsianWidth.txt` and
`DerivedGeneralCategory.txt`. Omitting the version argument uses the version
that the script was last updated for, which is also recorded in
`unicodeVersion` in the generated module.

The hand-written code in `Text.Megaparsec.Unicode` decides the width of the
characters below `simpleCharLimit` (U+0300) without consulting the tables at
all, since that is by far the most common case. The script checks that
this shortcut still agrees with the data and refuses to generate anything if
it does not, in which case both it and `charLength` need to be revisited.

## Releasing a new version

To release a new version of Megaparsec, follow these steps:

* Bump the version of the package in `megaparsec.cabal`.

* Create git tag and push it to the repo.

* Generate the distribution tarball by running:

  ```console
  $ cabal sdist
  ```

  This will write `megaparsec-X.Y.Z.tar.gz` to `dist-newstyle/sdist/`.

* To upload the tarball to Hackage, execute the following:

  ```console
  $ cabal upload --publish dist-newstyle/sdist/megaparsec-X.Y.Z.tar.gz
  ```

* Generate the documentation and upload it as well. Hackage normally builds
  documentation on its own, but uploading it manually makes sure that it is
  there:

  ```console
  $ cabal haddock --haddock-for-hackage
  $ cabal upload --documentation --publish dist-newstyle/megaparsec-X.Y.Z-docs.tar.gz
  ```
