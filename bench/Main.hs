module Main (main) where

import Lynceus

import Bench.Byte qualified as Byte
import Bench.Byte.Binary qualified as Byte.Binary
import Bench.Byte.Lexer qualified as Byte.Lexer
import Bench.Char qualified as Char
import Bench.Char.Lexer qualified as Char.Lexer
import Bench.Combinator qualified as Combinator
import Bench.Derived qualified as Derived
import Bench.Error qualified as Error
import Bench.Layout qualified as Layout
import Bench.Monad qualified as Monad
import Bench.Position qualified as Position
import Bench.Primitive qualified as Primitive
import Bench.Program qualified as Program
import Bench.Run qualified as Run
import Bench.Stream qualified as Stream
import Bench.Transformer qualified as Transformer
import Bench.Unicode qualified as Unicode

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ Run.benchmarks,
      Monad.benchmarks,
      Primitive.benchmarks,
      Derived.benchmarks,
      Combinator.benchmarks,
      Transformer.benchmarks,
      Stream.benchmarks,
      Position.benchmarks,
      Unicode.benchmarks,
      Error.benchmarks,
      Char.benchmarks,
      Char.Lexer.benchmarks,
      Layout.benchmarks,
      Byte.benchmarks,
      Byte.Lexer.benchmarks,
      Byte.Binary.benchmarks,
      Program.benchmarks
    ]
