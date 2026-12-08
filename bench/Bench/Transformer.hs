{-# LANGUAGE OverloadedStrings #-}

module Bench.Transformer (benchmarks) where

import Control.Monad
import Control.Monad.Accum (accum, add, look)
import Control.Monad.Cont (Cont, callCC, runCont)
import Control.Monad.Except (Except, catchError, runExcept, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.RWS.CPS qualified as C
import Control.Monad.RWS.Lazy qualified as L
import Control.Monad.RWS.Strict qualified as S
import Control.Monad.Reader
  ( Reader,
    ask,
    local,
    reader,
    runReader,
    runReaderT,
  )
import Control.Monad.State.Lazy qualified as L
import Control.Monad.State.Strict qualified as S
import Control.Monad.Trans.Accum (Accum, runAccum)
import Control.Monad.Trans.Identity
import Control.Monad.Writer.CPS qualified as C
import Control.Monad.Writer.Lazy qualified as L
import Control.Monad.Writer.Strict qualified as S
import Data.Char (isDigit, isLetter)
import Data.Monoid (Sum (..))
import Data.Set qualified as E
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Internal

-- | The instances of 'MonadParsec' for monad transformers over 'ParsecT'
-- and the instances of the classes of @mtl@ for 'ParsecT' over monads that
-- implement them.
benchmarks :: Group
benchmarks =
  group
    "transformer"
    [ accepting "ParsecT" methods items,
      accepting "StateT lazy" (L.evalStateT methods ()) items,
      accepting "StateT strict" (S.evalStateT methods ()) items,
      accepting "ReaderT" (runReaderT methods ()) items,
      accepting
        "WriterT lazy"
        (L.execWriterT (methods :: L.WriterT () Parser ()))
        items,
      accepting
        "WriterT strict"
        (S.execWriterT (methods :: S.WriterT () Parser ()))
        items,
      accepting
        "WriterT CPS"
        (C.execWriterT (methods :: C.WriterT () Parser ()))
        items,
      accepting
        "RWST lazy"
        (L.evalRWST (methods :: L.RWST () () () Parser ()) () ())
        items,
      accepting
        "RWST strict"
        (S.evalRWST (methods :: S.RWST () () () Parser ()) () ())
        items,
      accepting
        "RWST CPS"
        (C.evalRWST (methods :: C.RWST () () () Parser ()) () ())
        items,
      accepting "IdentityT" (runIdentityT methods) items,
      bench
        "MonadState"
        (nf (\s -> S.runState (runParserT stateful "" s) 0) as),
      bench
        "MonadReader"
        (nf (\s -> runReader (runParserT asking "" s) 0) as),
      bench
        "MonadReader local"
        (nf (\s -> runReader (runParserT local' "" s) 0) as),
      bench
        "MonadReader local failure"
        (nf (\s -> runReader (runParserT localFailing "" s) 0) as),
      bench
        "MonadWriter"
        (nf (\s -> S.runWriter (runParserT telling "" s)) as),
      bench
        "MonadWriter listen"
        (nf (\s -> S.runWriter (runParserT listening "" s)) as),
      bench
        "MonadWriter pass"
        (nf (\s -> S.runWriter (runParserT passing "" s)) as),
      bench
        "MonadAccum"
        (nf (\s -> runAccum (runParserT accumulating "" s) 0) as),
      bench
        "MonadCont"
        (nf (\s -> runCont (runParserT continuing "" s) id) as),
      bench
        "MonadError"
        (nf (\s -> runExcept (runParserT catching "" s)) as),
      bench "MonadIO" (nfIO (runParserT lifting "" as))
    ]
  where
    as = T.replicate 10000 "a"
    items = T.replicate 1000 "ab=12;"

-- | A parser of @key=value;@ items that calls every method of
-- 'MonadParsec'.
methods :: MonadParsec Void Text m => m ()
methods = skipMany $ do
  notFollowedBy eof
  void (hidden (label "key" (takeWhile1P Nothing isLetter)))
  void (lookAhead (single '='))
  void (observing (single '!'))
  void (observing (token equals E.empty))
  void (withRecovery (const (pure "")) (try (tokens (==) "13")))
  void (takeWhileP Nothing isDigit)
  void (takeP Nothing 1)
  mkParsec (\s -> Reply s NotConsumed (OK mempty ()))
  getParserState >>= updateParserState . const
  parseError (TrivialError 0 Nothing E.empty) <|> pure ()
  where
    equals x = if x == '=' then Just x else Nothing

-- | A parser that counts tokens with the methods of 'MonadState'.
stateful :: ParsecT Void Text (S.State Int) ()
stateful =
  skipMany (anySingle >> S.modify' (+ 1) >> S.state (\x -> ((), x)))

-- | A parser that reads the environment with the methods of 'MonadReader'
-- before every token.
asking :: ParsecT Void Text (Reader Int) ()
asking = skipMany (ask >> reader id >> anySingle)

-- | A parser that takes every token with a modified environment of
-- 'MonadReader'.
local' :: ParsecT Void Text (Reader Int) ()
local' = skipMany (local (+ 1) anySingle)

-- | Like 'local'', but the parser under the modified environment fails
-- with and without consuming input before every token.
localFailing :: ParsecT Void Text (Reader Int) ()
localFailing =
  skipMany $
    local (+ 1) (single 'b')
      <|> try (local (+ 1) (single 'a' *> single 'b'))
      <|> anySingle

-- | A parser that counts tokens with the methods of 'MonadWriter'.
telling :: ParsecT Void Text (S.Writer (Sum Int)) ()
telling = skipMany (anySingle >> S.tell (Sum 1) >> S.writer ((), Sum 1))

-- | A parser that listens to what taking every token writes.
listening :: ParsecT Void Text (S.Writer (Sum Int)) ()
listening = skipMany (S.listen anySingle)

-- | A parser that passes what taking every token writes through a
-- function.
passing :: ParsecT Void Text (S.Writer (Sum Int)) ()
passing = skipMany (S.pass ((\x -> (x, id)) <$> anySingle))

-- | A parser that counts tokens with the methods of 'MonadAccum'.
accumulating :: ParsecT Void Text (Accum (Sum Int)) ()
accumulating =
  skipMany (anySingle >> add 1 >> look >> accum (\x -> ((), x)))

-- | A parser that takes every token with an escape continuation.
continuing :: ParsecT Void Text (Cont r) ()
continuing = skipMany (callCC (\k -> anySingle >>= k))

-- | A parser that takes every token after an exception of 'MonadError' is
-- thrown and caught.
catching :: ParsecT Void Text (Except ()) ()
catching = skipMany (catchError (throwError ()) pure >> anySingle)

-- | A parser that performs an 'IO' action before every token.
lifting :: ParsecT Void Text IO ()
lifting = skipMany (liftIO (pure ()) >> anySingle)
