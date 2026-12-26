# Megaparsec

[![License FreeBSD](https://img.shields.io/badge/license-FreeBSD-brightgreen.svg)](https://opensource.org/licenses/BSD-2-Clause)
[![Hackage](https://img.shields.io/hackage/v/megaparsec.svg?style=flat)](https://hackage.haskell.org/package/megaparsec)
[![Stackage Nightly](https://www.stackage.org/package/megaparsec/badge/nightly)](https://www.stackage.org/nightly/package/megaparsec)
[![Stackage LTS](https://www.stackage.org/package/megaparsec/badge/lts)](https://www.stackage.org/lts/package/megaparsec)

* [Features](#features)
* [Documentation](#documentation)
* [Performance](#performance)
* [Comparison with other libraries](#comparison-with-other-libraries)
* [Related packages](#related-packages)
* [Prominent projects that use Megaparsec](#prominent-projects-that-use-megaparsec)
* [Links to announcements and blog posts](#links-to-announcements-and-blog-posts)
* [Contribution](#contribution)
* [License](#license)

Megaparsec is an industrial-strength monadic parser combinator library that
strikes a balance between speed, flexibility, and the quality of parse
errors.

## Features

* The combinators work in any instance of `MonadParsec`: `ParsecT` itself,
  and `StateT`, `ReaderT`, `WriterT`, and `RWST` wrapped around it, so
  state can backtrack along with the parser.
* Input can be `String`, strict or lazy `Text` and `ByteString`, `Seq
  Char`, tokens from an external lexer such as Alex
  ([`Text.Megaparsec.TokenStream`][tm-token-stream]), or any instance of
  the `Stream` type class.
* `tokens`, `takeWhileP`, `takeWhile1P`, and `takeP` consume runs of tokens
  at once and return them as chunks of the input, for example as slices of
  `Text` or `ByteString`, as Attoparsec does.
* Parse errors quote the offending line and underline the unexpected
  tokens. Errors can carry custom data, several of them can be reported at
  once after recovering with `withRecovery`, and `region` can add context
  to the errors of a part of the parser.
* [`Text.Megaparsec.Layout`][tm-layout] parses languages where indentation
  matters, such as Haskell or Python, by checking the [offside
  rule][offside-rule] before every token.
* [`Text.Megaparsec.Char.Lexer`][tm-char-lexer] and
  [`Text.Megaparsec.Byte.Lexer`][tm-byte-lexer] help with white space,
  comments, numbers, and literals, and
  [`Text.Megaparsec.Byte.Binary`][tm-byte-binary] parses numbers in binary
  formats.
* [`Text.Megaparsec.Debug`][tm-debug] traces what a parser consumes,
  returns, and expects.

## Documentation

The [documentation on Hackage][hackage] covers every module, and [the
tutorial][the-tutorial] walks through writing parsers with Megaparsec.

## Performance

The same CSV, log, and JSON parsers in Parsec, Attoparsec, Megaparsec, and
Flatparse, each written the way its library is meant to be used, take this
long and allocate this much per document of 85–192 KB:

| | Parsec | Attoparsec | Megaparsec | Flatparse |
|---|---:|---:|---:|---:|
| CSV, time | 11.0 ms | 1.00 ms | 626 μs | 507 μs |
| CSV, allocated | 62.2 MB | 7.90 MB | 5.83 MB | 2.83 MB |
| Log, time | 7.94 ms | 711 μs | 231 μs | 185 μs |
| Log, allocated | 54.0 MB | 6.52 MB | 2.50 MB | 1.14 MB |
| JSON, time | 23.7 ms | 4.84 ms | 4.60 ms | 997 μs |
| JSON, allocated | 149 MB | 28.4 MB | 25.5 MB | 4.13 MB |

The parsers, the documents, and the details of the setup are in
[megaparsec-10-comparative-benchmarks][comparative-benchmarks]. Megaparsec's
own benchmarks in [`bench`](bench) measure the allocations and instructions
of every primitive and of complete parsers, and CI checks the allocations of
every change against them.

## Comparison with other libraries

* [Parsec][parsec] is what Megaparsec started as a fork of. Megaparsec adds
  the chunk primitives, which make it several times faster, error messages
  with the offending line, custom error data, several errors per parse,
  error recovery, and indentation-sensitive parsing.
* [Attoparsec][attoparsec] is designed for machine-generated data and can
  parse input that arrives in chunks, which Megaparsec cannot. Its error
  messages say what failed but not where. In the benchmarks above,
  Megaparsec is as fast or faster.
* [Flatparse][flatparse] is the fastest of the four, but it parses only
  strict `ByteString` and leaves error messages and source positions to its
  user.
* [Trifecta][trifecta] also produces good error messages, but it depends on
  `lens`, cannot parse `Text`, and has little documentation.
* [Earley][earley] parses context-free grammars safely. Megaparsec is lower
  level but faster, and it can parse grammars that need state or are not
  context-free.

## Related packages

The following packages are designed to be used with Megaparsec (open a PR if
you want to add something to the list):

* [`hspec-megaparsec`](https://hackage.haskell.org/package/hspec-megaparsec)—utilities
  for testing Megaparsec parsers with
  [Hspec](https://hackage.haskell.org/package/hspec).
* [`replace-megaparsec`](https://hackage.haskell.org/package/replace-megaparsec)—Stream
  editing and find-and-replace with Megaparsec.
* [`cassava-megaparsec`](https://hackage.haskell.org/package/cassava-megaparsec)—Megaparsec
  parser of CSV files that plays nicely with
  [Cassava](https://hackage.haskell.org/package/cassava).
* [`parser-combinators`](https://hackage.haskell.org/package/parser-combinators)—provides permutation and expression parsers [previously bundled with Megaparsec](https://markkarpov.com/post/megaparsec-7.html#parsercombinators-grows-megaparsec-shrinks).
* [`faster-megaparsec`](https://hackage.haskell.org/package/faster-megaparsec)—speeds up parsing
  by trying a simple `MonadParsec` instance and falling back to `ParsecT` to report errors.
* [`headed-megaparsec`](https://hackage.haskell.org/package/headed-megaparsec)—helps
  produce more informative parsers by distinguishing a parser's “head” from
  its “body”.
* [`htoml-megaparsec`](https://hackage.haskell.org/package/htoml-megaparsec)—a
  parser for [TOML](https://toml.io) files built with Megaparsec.

## Prominent projects that use Megaparsec

Some prominent projects that use Megaparsec:

* [Dhall](https://github.com/dhall-lang/dhall-haskell)—an advanced
  configuration language
* [hnix](https://github.com/haskell-nix/hnix)—re-implementation of the Nix
  language in Haskell
* [Hledger](https://github.com/simonmichael/hledger)—an accounting tool
* [MMark](https://github.com/mmark-md/mmark)—strict markdown processor for
  writers

## Links to announcements and blog posts

Here are some blog posts, mainly announcing new features of the project and
describing what sort of things they make possible:

* [Megaparsec 8](https://markkarpov.com/post/megaparsec-8.html)
* [Megaparsec 7](https://markkarpov.com/post/megaparsec-7.html)
* [Evolution of error messages](https://markkarpov.com/post/evolution-of-error-messages.html)
* [A major upgrade to Megaparsec: more speed, more power](https://markkarpov.com/post/megaparsec-more-speed-more-power.html)
* [Latest additions to Megaparsec](https://markkarpov.com/post/latest-additions-to-megaparsec.html)
* [Announcing Megaparsec 5](https://markkarpov.com/post/announcing-megaparsec-5.html)
* [Megaparsec 4 and 5](https://markkarpov.com/post/megaparsec-4-and-5.html)
* [The original Megaparsec 4.0.0 announcement][original-announcement]

## Contribution

Issues (bugs, feature requests, or other feedback) may be reported in [the
GitHub issue tracker for this
project](https://github.com/mrkkrp/megaparsec/issues).

Pull requests are also welcome. If you would like to contribute to the
project, you may find [this document][hacking] helpful.

## License

Copyright © 2015–present Megaparsec contributors\
Copyright © 2007 Paolo Martini\
Copyright © 1999–2000 Daan Leijen

Distributed under FreeBSD license.

[hackage]: https://hackage.haskell.org/package/megaparsec
[the-tutorial]: https://markkarpov.com/tutorial/megaparsec.html
[hacking]: ./HACKING.md
[comparative-benchmarks]: https://github.com/mrkkrp/megaparsec-10-comparative-benchmarks

[tm-char-lexer]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-Char-Lexer.html
[tm-byte-lexer]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-Byte-Lexer.html
[tm-byte-binary]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-Byte-Binary.html
[tm-debug]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-Debug.html
[tm-layout]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-Layout.html
[tm-token-stream]: https://hackage.haskell.org/package/megaparsec/docs/Text-Megaparsec-TokenStream.html

[attoparsec]: https://hackage.haskell.org/package/attoparsec
[offside-rule]: https://doi.org/10.1145/365230.365257
[parsec]: https://hackage.haskell.org/package/parsec
[trifecta]: https://hackage.haskell.org/package/trifecta
[earley]: https://hackage.haskell.org/package/Earley
[flatparse]: https://hackage.haskell.org/package/flatparse

[original-announcement]: https://mail.haskell.org/pipermail/haskell-cafe/2015-September/121530.html
