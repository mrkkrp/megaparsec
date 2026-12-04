module Main (main) where

import Lynceus

import qualified Bench.Byte as Byte
import qualified Bench.Byte.Binary as Byte.Binary
import qualified Bench.Byte.Lexer as Byte.Lexer
import qualified Bench.Char as Char
import qualified Bench.Char.Lexer as Char.Lexer
import qualified Bench.Combinator as Combinator
import qualified Bench.Derived as Derived
import qualified Bench.Error as Error
import qualified Bench.Monad as Monad
import qualified Bench.Position as Position
import qualified Bench.Primitive as Primitive
import qualified Bench.Program as Program
import qualified Bench.Run as Run
import qualified Bench.Stream as Stream
import qualified Bench.Transformer as Transformer
import qualified Bench.Unicode as Unicode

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
      Byte.benchmarks,
      Byte.Lexer.benchmarks,
      Byte.Binary.benchmarks,
      Program.benchmarks
    ]
