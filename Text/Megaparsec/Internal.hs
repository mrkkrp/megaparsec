{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      :  Text.Megaparsec.Internal
-- Copyright   :  © 2015–present Megaparsec contributors
--                © 2007 Paolo Martini
--                © 1999–2001 Daan Leijen
-- License     :  FreeBSD
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- Internal definitions. Versioning rules do not apply here. Please do not
-- rely on these unless you really know what you're doing.
--
-- @since 6.5.0
module Text.Megaparsec.Internal
  ( -- * Data types
    Reply (..),
    Consumption (..),
    Result (..),
    ParsecT (..),

    -- * Helper functions
    toHints,
    withHints,
    runParsecT,
    withParsecT,
  )
where

import Control.Applicative
import Control.Monad
import Control.Monad.Accum
import Control.Monad.Cont.Class
import Control.Monad.Error.Class
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Reader.Class
import Control.Monad.State.Class
import Control.Monad.Trans
import Control.Monad.Writer.Class
import Data.Kind (Type)
import Data.List.NonEmpty qualified as NE
import Data.Semigroup
import Data.Set (Set)
import Data.Set qualified as E
import GHC.Magic (oneShot)

import Text.Megaparsec.Class
import Text.Megaparsec.Error
import Text.Megaparsec.State
import Text.Megaparsec.Stream

----------------------------------------------------------------------------
-- Data types

-- | All information available after parsing. This includes consumption of
-- input, success (with the returned value) or failure (with the parse
-- error), and the parser state at the end of parsing. 'Reply' can also be
-- used to resume parsing.
--
-- See also: 'Consumption', 'Result'.
data Reply e s a = Reply (State s e) Consumption (Result s e a)
  deriving (Functor)

-- | Whether the input has been consumed or not.
--
-- See also: 'Result', 'Reply'.
data Consumption
  = -- | Some part of the input stream was consumed
    Consumed
  | -- | No input was consumed
    NotConsumed

-- | Whether the parser has failed or not. On success we include the
-- resulting value, on failure we include a 'ParseError'.
--
-- See also: 'Consumption', 'Reply'.
data Result s e a
  = -- | Parser succeeded
    OK a
  | -- | Parser failed
    Error (ParseError s e)
  deriving (Functor)

-- | @'ParsecT' e s m a@ is a parser with custom error data component @e@,
-- stream type @s@, underlying monad @m@, and return type @a@.
type ParsecT :: Type -> Type -> (Type -> Type) -> Type -> Type
newtype ParsecT e s m a = ParsecT
  { unParser ::
      forall b.
      State s e ->
      (a -> State s e -> m b) -> -- consumed-OK
      (ParseError s e -> State s e -> m b) -> -- consumed-error
      (a -> State s e -> m b) -> -- empty-OK
      (ParseError s e -> State s e -> m b) -> -- empty-error
      m b
  }

-- | @since 5.3.0
instance (Stream s, Semigroup a) => Semigroup (ParsecT e s m a) where
  (<>) = liftA2 (<>)
  {-# INLINE (<>) #-}
  sconcat = fmap sconcat . sequence
  {-# INLINE sconcat #-}

-- | @since 5.3.0
instance (Stream s, Monoid a) => Monoid (ParsecT e s m a) where
  mempty = pure mempty
  {-# INLINE mempty #-}
  mappend = (<>)
  {-# INLINE mappend #-}
  mconcat = fmap mconcat . sequence
  {-# INLINE mconcat #-}

instance Functor (ParsecT e s m) where
  fmap = pMap
  x <$ p = pMap (const x) p
  {-# INLINE (<$) #-}

pMap :: (a -> b) -> ParsecT e s m a -> ParsecT e s m b
pMap f p = ParsecT $ \s cok cerr eok eerr ->
  unParser
    p
    s
    (oneShot2 $ \x -> cok (f x))
    cerr
    (oneShot2 $ \x -> eok (f x))
    eerr
{-# INLINE pMap #-}

-- | 'pure' returns a parser that __succeeds__ without consuming input.
instance Stream s => Applicative (ParsecT e s m) where
  pure = pPure
  (<*>) = pAp
  liftA2 f p1 p2 = pAp (pMap f p1) p2
  {-# INLINE liftA2 #-}
  p1 *> p2 = p1 `pBind` const p2
  {-# INLINE (*>) #-}
  p1 <* p2 = do x1 <- p1; void p2; return x1
  {-# INLINE (<*) #-}

pPure :: a -> ParsecT e s m a
pPure x = ParsecT $ \s _ _ eok _ -> eok x s
{-# INLINE pPure #-}

pAp ::
  ParsecT e s m (a -> b) ->
  ParsecT e s m a ->
  ParsecT e s m b
pAp m k = ParsecT $ \s cok cerr eok eerr ->
  let mcok = oneShot2 $ \x s' ->
        let cok' = oneShot2 $ \y -> cok (x y)
         in unParser k s' cok' cerr cok' cerr
      meok = oneShot2 $ \x s' ->
        unParser
          k
          s'
          (oneShot2 $ \y -> cok (x y))
          cerr
          (oneShot2 $ \y -> eok (x y))
          eerr
   in unParser m s mcok cerr meok eerr
{-# INLINE pAp #-}

-- | 'empty' is a parser that __fails__ without consuming input.
instance (Ord e, Stream s) => Alternative (ParsecT e s m) where
  empty = mzero
  (<|>) = mplus
  many = pMany
  some = pSome

pMany :: Stream s => ParsecT e s m a -> ParsecT e s m [a]
pMany p = ParsecT $ \s cok cerr eok _ ->
  let go f ok s' =
        unParser
          p
          s'
          (\x -> go (f . (x :)) cok)
          cerr
          (\x -> go (f . (x :)) ok)
          (\err s'' -> ok (f []) (setHints (hintsOf s'' err) s'))
   in go id eok s
{-# INLINE pMany #-}

pSome :: Stream s => ParsecT e s m a -> ParsecT e s m [a]
pSome p = liftA2 (:) p (pMany p)
{-# INLINE pSome #-}

-- | 'return' returns a parser that __succeeds__ without consuming input.
instance Stream s => Monad (ParsecT e s m) where
  return = pure
  (>>=) = pBind

pBind ::
  ParsecT e s m a ->
  (a -> ParsecT e s m b) ->
  ParsecT e s m b
pBind m k = ParsecT $ \s cok cerr eok eerr ->
  let mcok = oneShot2 $ \x s' -> unParser (k x) s' cok cerr cok cerr
      meok = oneShot2 $ \x s' -> unParser (k x) s' cok cerr eok eerr
   in unParser m s mcok cerr meok eerr
{-# INLINE pBind #-}

instance Stream s => MonadFail (ParsecT e s m) where
  fail = pFail

pFail :: String -> ParsecT e s m a
pFail msg = ParsecT $ \s@(State _ o _ _ _) _ _ _ eerr ->
  let d = E.singleton (ErrorFail msg)
   in eerr (FancyError o d) s
{-# INLINE pFail #-}

instance (Stream s, MonadIO m) => MonadIO (ParsecT e s m) where
  liftIO = lift . liftIO

instance (Stream s, MonadReader r m) => MonadReader r (ParsecT e s m) where
  ask = lift ask
  local f = hoistP (local f)

instance (Stream s, MonadState st m) => MonadState st (ParsecT e s m) where
  get = lift get
  put = lift . put

hoistP ::
  Monad m =>
  (m (Reply e s a) -> m (Reply e s b)) ->
  ParsecT e s m a ->
  ParsecT e s m b
hoistP h p = mkParsecT (h . runParsecT p)

-- | @since 9.5.0
instance (Stream s, MonadWriter w m) => MonadWriter w (ParsecT e s m) where
  writer = lift . writer
  tell w = lift (tell w)
  listen = hoistP (fmap (\(repl, w) -> fmap (,w) repl) . listen)
  pass = hoistP $ \m -> pass $ do
    Reply st consumption r <- m
    let (r', ww') = case r of
          OK (x, ww) -> (OK x, ww)
          Error e -> (Error e, id)
    return (Reply st consumption r', ww')

-- | @since 10.0.0
instance (Stream s, MonadAccum w m) => MonadAccum w (ParsecT e s m) where
  look = lift look
  add = lift . add
  accum = lift . accum

instance (Stream s, MonadCont m) => MonadCont (ParsecT e s m) where
  callCC f = mkParsecT $ \s ->
    callCC $ \c ->
      runParsecT (f (\a -> mkParsecT $ \s' -> c (pack s' a))) s
    where
      pack s a = Reply s NotConsumed (OK a)

instance (Stream s, MonadError e' m) => MonadError e' (ParsecT e s m) where
  throwError = lift . throwError
  p `catchError` h = mkParsecT $ \s ->
    runParsecT p s `catchError` \e ->
      runParsecT (h e) s

mkParsecT ::
  Monad m =>
  (State s e -> m (Reply e s a)) ->
  ParsecT e s m a
mkParsecT k = ParsecT $ \s cok cerr eok eerr -> do
  (Reply s' consumption result) <- k s
  case consumption of
    Consumed ->
      case result of
        OK x -> cok x s'
        Error e -> cerr e s'
    NotConsumed ->
      case result of
        OK x -> eok x s'
        Error e -> eerr e s'
{-# INLINE mkParsecT #-}

pmkParsec ::
  (State s e -> Reply e s a) ->
  ParsecT e s m a
pmkParsec k = ParsecT $ \s cok cerr eok eerr ->
  let (Reply s' consumption result) = k s
   in case consumption of
        Consumed ->
          case result of
            OK x -> cok x s'
            Error e -> cerr e s'
        NotConsumed ->
          case result of
            OK x -> eok x s'
            Error e -> eerr e s'
{-# INLINE pmkParsec #-}

-- | 'mzero' is a parser that __fails__ without consuming input.
--
-- __Note__: strictly speaking, this instance is unlawful. The right zero
-- law does not hold, e.g. in general this is not true:
--
-- > v >> mzero = mzero
--
-- However, @'try' (v >> mzero)@ fails without consuming input, like
-- 'mzero'.
instance (Ord e, Stream s) => MonadPlus (ParsecT e s m) where
  mzero = pZero
  mplus = pPlus

pZero :: ParsecT e s m a
pZero = ParsecT $ \s@(State _ o _ _ _) _ _ _ eerr ->
  eerr (TrivialError o Nothing E.empty) s
{-# INLINE pZero #-}

pPlus ::
  (Ord e, Stream s) =>
  ParsecT e s m a ->
  ParsecT e s m a ->
  ParsecT e s m a
pPlus m n = ParsecT $ \s cok cerr eok eerr ->
  let meerr = oneShot2 $ \err ms ->
        let ncerr = oneShot2 $ \err' s' ->
              cerr (err' <> withHints ms err) (longestMatch ms s')
            neok = oneShot2 $ \x s' ->
              eok x (addHints (hintsOf ms err) s')
            neerr = oneShot2 $ \err' s' ->
              let e = err' <> err
                  o = stateOffset s
                  lost = case e of
                    TrivialError o' _ _ | o' == o -> E.empty
                    _ -> toHints o err <> toHints o err'
                  hs = stateHints ms <> stateHints s' <> lost
               in eerr e (setHints hs (longestMatch ms s'))
         in unParser n s cok ncerr neok neerr
   in unParser m s cok cerr eok meerr
{-# INLINE pPlus #-}

-- | From two states, return the one with the greater number of processed
-- tokens. If the numbers of processed tokens are equal, prefer the second
-- state.
longestMatch :: State s e -> State s e -> State s e
longestMatch s1@(State _ o1 _ _ _) s2@(State _ o2 _ _ _) =
  case o1 `compare` o2 of
    LT -> s2
    EQ -> s2
    GT -> s1
{-# INLINE longestMatch #-}

-- | @since 6.0.0
instance (Stream s, MonadFix m) => MonadFix (ParsecT e s m) where
  mfix f = mkParsecT $ \s -> mfix $ \(~(Reply _ _ result)) -> do
    let a = case result of
          OK a' -> a'
          Error _ -> error "mfix ParsecT"
    runParsecT (f a) s

instance Stream s => MonadTrans (ParsecT e s) where
  lift amb = ParsecT $ \s _ _ eok _ ->
    amb >>= \a -> eok a s

instance (Ord e, Stream s) => MonadParsec e s (ParsecT e s m) where
  parseError = pParseError
  label = pLabel
  try = pTry
  lookAhead = pLookAhead
  notFollowedBy = pNotFollowedBy
  withRecovery = pWithRecovery
  observing = pObserving
  eof = pEof
  {-# INLINE eof #-}
  token = pToken
  tokens = pTokens
  takeWhileP = pTakeWhileP
  takeWhile1P = pTakeWhile1P
  takeP = pTakeP
  getParserState = pGetParserState
  updateParserState = pUpdateParserState
  mkParsec = pmkParsec

pParseError ::
  ParseError s e ->
  ParsecT e s m a
pParseError e = ParsecT $ \s _ _ _ eerr -> eerr e s
{-# INLINE pParseError #-}

pLabel :: Stream s => String -> ParsecT e s m a -> ParsecT e s m a
pLabel l p = ParsecT $ \(State input o pst de hs) cok cerr eok eerr ->
  let el = Label <$> NE.nonEmpty l
      cok' = oneShot2 $ \x s' ->
        case el of
          Nothing -> cok x (setHints E.empty s')
          Just _ -> cok x s'
      eok' = oneShot2 $ \x s' -> eok x (relabelHints hs el s')
      eerr' = oneShot2 $ \err s' ->
        let err' = case err of
              TrivialError pos us _ ->
                TrivialError pos us (maybe E.empty E.singleton el)
              _ -> err
         in eerr err' (relabelHints hs el s')
   in unParser p (State input o pst de E.empty) cok' cerr eok' eerr'
{-# INLINE pLabel #-}

pTry :: Stream s => ParsecT e s m a -> ParsecT e s m a
pTry p = ParsecT $ \s cok _ eok eerr ->
  let cerr' = oneShot2 $ \err s' -> eerr (withHints s' err) s
      eerr' = oneShot2 $ \err s' -> eerr err (copyHints s' s)
   in unParser p s cok cerr' eok eerr'
{-# INLINE pTry #-}

pLookAhead :: ParsecT e s m a -> ParsecT e s m a
pLookAhead p = ParsecT $ \s _ cerr eok eerr ->
  let eok' a _ = eok a s
   in unParser p s eok' cerr eok' eerr
{-# INLINE pLookAhead #-}

pNotFollowedBy :: Stream s => ParsecT e s m a -> ParsecT e s m ()
pNotFollowedBy p = ParsecT $ \s@(State input o _ _ _) _ _ eok eerr ->
  let what = maybe EndOfInput (Tokens . NE.singleton . fst) (take1_ input)
      unexpected u = TrivialError o (pure u) E.empty
      cok' _ _ = eerr (unexpected what) s
      cerr' _ _ = eok () s
      eok' _ _ = eerr (unexpected what) s
      eerr' _ _ = eok () s
   in unParser p s cok' cerr' eok' eerr'
{-# INLINE pNotFollowedBy #-}

pWithRecovery ::
  Stream s =>
  (ParseError s e -> ParsecT e s m a) ->
  ParsecT e s m a ->
  ParsecT e s m a
pWithRecovery r p = ParsecT $ \s cok cerr eok eerr ->
  let recover ok rerr err ms =
        let rok k x s' = k x (setHints (hintsOf s' err) s')
            rerr' _ _ = rerr err ms
         in unParser (r (withHints ms err)) ms (rok cok) rerr' (rok ok) rerr'
   in unParser p s cok (recover cok cerr) eok (recover eok eerr)
{-# INLINE pWithRecovery #-}

pObserving ::
  Stream s =>
  ParsecT e s m a ->
  ParsecT e s m (Either (ParseError s e) a)
pObserving p = ParsecT $ \s cok _ eok _ ->
  let cerr' err s' = cok (Left (withHints s' err)) (setHints E.empty s')
      eerr' err s' =
        eok (Left (withHints s' err)) (setHints (hintsOf s' err) s')
   in unParser p s (cok . Right) cerr' (eok . Right) eerr'
{-# INLINE pObserving #-}

pEof :: forall e s m. Stream s => ParsecT e s m ()
pEof = ParsecT $ \s@(State input o pst de hs) _ _ eok eerr ->
  case take1_ input of
    Nothing -> eok () s
    Just (x, _) ->
      let us = (pure . Tokens . NE.singleton) x
          ps = E.singleton EndOfInput
       in eerr
            (TrivialError o us ps)
            (State input o pst de hs)
{-# INLINE pEof #-}

pToken ::
  forall e s m a.
  Stream s =>
  (Token s -> Maybe a) ->
  Set (ErrorItem 'Expected (Token s)) ->
  ParsecT e s m a
pToken test ps = ParsecT $ \s@(State input o pst de hs) cok _ _ eerr ->
  case take1_ input of
    Nothing ->
      let us = pure EndOfInput
       in eerr (TrivialError o us ps) s
    Just (c, cs) ->
      case test c of
        Nothing ->
          let us = (Just . Tokens . NE.singleton) c
           in eerr
                (TrivialError o us ps)
                (State input o pst de hs)
        Just x ->
          cok x (State cs (o + 1) pst de E.empty)
{-# INLINE pToken #-}

pTokens ::
  forall e s m.
  Stream s =>
  (Tokens s -> Tokens s -> Bool) ->
  Tokens s ->
  ParsecT e s m (Tokens s)
pTokens f tts = ParsecT $ \s@(State input o pst de hs) cok _ eok eerr ->
  let unexpected pos' u =
        let us = pure u
            ps = (E.singleton . Tokens . NE.fromList . chunkToTokens @s) tts
         in TrivialError pos' us ps
      len = chunkLength @s tts
   in case takeN_ len input of
        Nothing ->
          eerr (unexpected o EndOfInput) s
        Just (tts', input') ->
          if f tts tts'
            then
              let st = State input' (o + len) pst de
               in if chunkEmpty @s tts
                    then eok tts' (st hs)
                    else cok tts' (st E.empty)
            else
              let ps = (Tokens . NE.fromList . chunkToTokens @s) tts'
               in eerr (unexpected o ps) (State input o pst de hs)
{-# INLINE pTokens #-}

pTakeWhileP ::
  forall e s m.
  Stream s =>
  Maybe String ->
  (Token s -> Bool) ->
  ParsecT e s m (Tokens s)
pTakeWhileP ml f = ParsecT $ \(State input o pst de hs) cok _ eok _ ->
  let (ts, input') = takeWhile_ f input
      len = chunkLength @s ts
      hs' =
        case ml >>= NE.nonEmpty of
          Nothing -> E.empty
          Just l -> (E.singleton . Label) l
   in -- NOTE Forcing the rest of the input and the new state keeps GHC from
      -- allocating thunks for them when the continuation is unknown; 'len'
      -- has already forced the token that stopped 'takeWhile_'.
      input' `seq`
        if chunkEmpty @s ts
          then eok ts $! State input' (o + len) pst de (hs <> hs')
          else cok ts $! State input' (o + len) pst de hs'
{-# INLINE pTakeWhileP #-}

pTakeWhile1P ::
  forall e s m.
  Stream s =>
  Maybe String ->
  (Token s -> Bool) ->
  ParsecT e s m (Tokens s)
pTakeWhile1P ml f = ParsecT $ \(State input o pst de hs) cok _ _ eerr ->
  let (ts, input') = takeWhile_ f input
      len = chunkLength @s ts
      el = Label <$> (ml >>= NE.nonEmpty)
      ps = maybe E.empty E.singleton el
   in if chunkEmpty @s ts
        then
          let us = pure $
                case take1_ input of
                  Nothing -> EndOfInput
                  Just (t, _) -> Tokens (NE.singleton t)
           in eerr
                (TrivialError o us ps)
                (State input o pst de hs)
        else cok ts $! State input' (o + len) pst de ps
{-# INLINE pTakeWhile1P #-}

pTakeP ::
  forall e s m.
  Stream s =>
  Maybe String ->
  Int ->
  ParsecT e s m (Tokens s)
pTakeP ml n' = ParsecT $ \s@(State input o pst de hs) cok _ eok eerr ->
  let n = max 0 n'
      el = Label <$> (ml >>= NE.nonEmpty)
      ps = maybe E.empty E.singleton el
   in case takeN_ n input of
        Nothing ->
          eerr (TrivialError o (pure EndOfInput) ps) s
        Just (ts, input') ->
          let len = chunkLength @s ts
              st = State input' (o + len) pst de
           in if len /= n
                then
                  eerr
                    (TrivialError (o + len) (pure EndOfInput) ps)
                    (State input o pst de hs)
                else
                  -- NOTE When nothing has been taken we must report that no
                  -- input has been consumed, otherwise e.g. ('<|>') would
                  -- not try its second branch after this parser.
                  if chunkEmpty @s ts
                    then eok ts (st hs)
                    else cok ts (st E.empty)
{-# INLINE pTakeP #-}

pGetParserState :: ParsecT e s m (State s e)
pGetParserState = ParsecT $ \s _ _ eok _ -> eok s s
{-# INLINE pGetParserState #-}

pUpdateParserState :: (State s e -> State s e) -> ParsecT e s m ()
pUpdateParserState f = ParsecT $ \s _ _ eok _ -> eok () (f s)
{-# INLINE pUpdateParserState #-}

-- | 'oneShot' for continuations of two arguments.
oneShot2 :: (a -> b -> c) -> a -> b -> c
oneShot2 f = oneShot (\a -> oneShot (f a))
{-# INLINE oneShot2 #-}

----------------------------------------------------------------------------
-- Helper functions

-- | Return the expected items of a 'TrivialError' if it is at the given
-- offset.
toHints ::
  -- | Current offset in the input stream
  Int ->
  -- | Parse error to convert
  ParseError s e ->
  Set (ErrorItem 'Expected (Token s))
toHints streamPos = \case
  TrivialError errOffset _ ps ->
    -- NOTE This is important to check here that the error indeed has
    -- happened at the same position as current position of stream because
    -- there might have been backtracking with 'try' and in that case we
    -- must not convert such a parse error to hints.
    if streamPos == errOffset
      then ps
      else E.empty
  FancyError _ _ -> E.empty
{-# INLINE toHints #-}

-- | Add the 'stateHints' of a 'State' to a 'TrivialError' at its
-- 'stateOffset'.
withHints :: Stream s => State s e -> ParseError s e -> ParseError s e
withHints s = \case
  TrivialError o us ps
    | o == stateOffset s ->
        TrivialError o us (E.union ps (stateHints s))
  e -> e
{-# INLINE withHints #-}

-- | Replace the 'stateHints' of a 'State'.
--
-- It is inlined only in the last phase because a case on the 'State' that
-- appears earlier prevents GHC from eta-expanding recursive parsers, such
-- as the one behind @many@ of "Control.Monad.Combinators".
setHints :: Set (ErrorItem 'Expected (Token s)) -> State s e -> State s e
setHints hs s = s{stateHints = hs}
{-# INLINE [0] setHints #-}

-- | Give a 'State' the 'stateHints' of another one, see 'setHints'.
copyHints :: State s e -> State s e -> State s e
copyHints s' s = s{stateHints = stateHints s'}
{-# INLINE [0] copyHints #-}

-- | Add to the 'stateHints' of a 'State', see 'setHints'.
addHints ::
  Stream s =>
  Set (ErrorItem 'Expected (Token s)) ->
  State s e ->
  State s e
addHints hs s = s{stateHints = hs <> stateHints s}
{-# INLINE [0] addHints #-}

-- | Replace the 'stateHints' of a 'State' with the given hints, adding the
-- given label if the 'State' has hints, see 'setHints'.
relabelHints ::
  Stream s =>
  Set (ErrorItem 'Expected (Token s)) ->
  Maybe (ErrorItem 'Expected (Token s)) ->
  State s e ->
  State s e
relabelHints hs el s = s{stateHints = maybe hs relabel el}
  where
    relabel l
      | E.null (stateHints s) = hs
      | otherwise = E.insert l hs
{-# INLINE [0] relabelHints #-}

-- | 'stateHints' together with the 'toHints' of a 'ParseError' reported at
-- the same 'State'.
hintsOf ::
  Stream s =>
  State s e ->
  ParseError s e ->
  Set (ErrorItem 'Expected (Token s))
hintsOf s e = stateHints s <> toHints (stateOffset s) e
{-# INLINE hintsOf #-}

-- | Low-level unpacking of the 'ParsecT' type.
runParsecT ::
  Monad m =>
  -- | Parser to run
  ParsecT e s m a ->
  -- | Initial state
  State s e ->
  m (Reply e s a)
runParsecT p s = unParser p s cok cerr eok eerr
  where
    cok a s' = return $ Reply s' Consumed (OK a)
    cerr err s' = return $ Reply s' Consumed (Error err)
    eok a s' = return $ Reply s' NotConsumed (OK a)
    eerr err s' = return $ Reply s' NotConsumed (Error err)

-- | Transform any custom errors thrown by the parser using the given
-- function. Similar in function and purpose to @withExceptT@.
--
-- __Note__ that the inner parser will start with an empty collection of
-- “delayed” 'ParseError's. Any delayed 'ParseError's produced in the inner
-- parser will be lifted by applying the provided function and added to the
-- collection of delayed parse errors of the outer parser.
--
-- @since 7.0.0
withParsecT ::
  forall e e' s m a.
  Ord e' =>
  (e -> e') ->
  -- | Inner parser
  ParsecT e s m a ->
  -- | Outer parser
  ParsecT e' s m a
withParsecT f p =
  ParsecT $ \s cok cerr eok eerr ->
    let s' =
          s
            { stateParseErrors = []
            }
        adjustState :: State s e -> State s e'
        adjustState st =
          st
            { stateParseErrors =
                (mapParseError f <$> stateParseErrors st)
                  ++ stateParseErrors s
            }
        cok' x st = cok x (adjustState st)
        cerr' e st = cerr (mapParseError f e) (adjustState st)
        eok' x st = eok x (adjustState st)
        eerr' e st = eerr (mapParseError f e) (adjustState st)
     in unParser p s' cok' cerr' eok' eerr'
{-# INLINE withParsecT #-}
