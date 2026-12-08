{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Text.MegaparsecSpec (spec) where

import Control.Applicative qualified as A
import Control.Monad (ap, forM_, guard, unless, void, when)
import Control.Monad.Accum (accum, add, look)
import Control.Monad.Cont (Cont, callCC, runCont)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Fix (MonadFix, mfix)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Identity (runIdentity)
import Control.Monad.RWS.Class (MonadRWS)
import Control.Monad.RWS.Lazy qualified as L
import Control.Monad.RWS.Strict qualified as S
import Control.Monad.Reader (Reader, ask, asks, local, runReader, runReaderT)
import Control.Monad.State.Class (MonadState, get, modify, put)
import Control.Monad.State.Lazy qualified as L
import Control.Monad.State.Strict qualified as S
import Control.Monad.Trans.Accum (Accum, evalAccum)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (Except, runExcept)
import Control.Monad.Trans.RWS.CPS qualified as C
import Control.Monad.Trans.Writer.CPS qualified as C
import Control.Monad.Writer.Class (MonadWriter, censor, listen, pass, tell)
import Control.Monad.Writer.Lazy qualified as L
import Control.Monad.Writer.Strict qualified as S
import Data.Bifunctor (first)
import Data.Char (isLetter, toUpper)
import Data.Foldable (asum)
import Data.List (isPrefixOf)
import Data.List qualified as DL
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Semigroup
import Data.Sequence qualified as Seq
import Data.Set qualified as E
import Data.String
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Void
import System.IO (stdout)
import Test.Hspec
import Test.QuickCheck hiding (label)
import Prelude hiding (concat, span)

import Test.Hspec.Megaparsec.AdHoc
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.Internal qualified as Internal
import Text.Megaparsec.State (initialState)

spec :: Spec
spec = do
  describe "ParsecT Semigroup instance" $
    it "is associative" $
      property $ \p q r ->
        agree
          ((listP p <> listP q) <> listP r)
          (listP p <> (listP q <> listP r))

  describe "ParsecT Monoid instance" $
    it "has mempty as the identity" $
      property $ \p ->
        agree (mempty <> listP p) (listP p)
          .&&. agree (listP p <> mempty) (listP p)

  describe "ParsecT Functor instance" $ do
    it "obeys identity law" $
      property $ \p ->
        agree (fmap id (fromDesc p)) (fromDesc p)
    it "obeys composition law" $
      property $ \(Fn (f :: Int -> Int)) (Fn (g :: Int -> Int)) p ->
        agree (fmap (f . g) (fromDesc p)) ((fmap f . fmap g) (fromDesc p))

  describe "ParsecT Applicative instance" $ do
    it "obeys identity law" $
      property $ \v ->
        agree (pure id <*> fromDesc v) (fromDesc v)
    it "obeys composition law" $
      property $ \f u g v w ->
        agree
          (pure (.) <*> fromDescF f u <*> fromDescF g v <*> fromDesc w)
          (fromDescF f u <*> (fromDescF g v <*> fromDesc w))
    it "obeys homomorphism law" $
      property $ \(Fn (f :: Int -> Int)) x ->
        agree (pure f <*> pure x) (pure (f x))
    it "obeys interchange law" $
      property $ \f u y ->
        agree (fromDescF f u <*> pure y) (pure ($ y) <*> fromDescF f u)
    describe "(<*>)" $
      context "when first parser succeeds without consuming" $
        context "when second parser fails consuming input" $
          it "fails consuming input" $
            do
              let p = m <*> n
                  m = return (\x -> 'a' : x)
                  n = string "bc" <* empty
                  s = "bc"
              prs p s `shouldFailWith` err 2 mempty
              prs' p s `failsLeaving` ""
    describe "(*>)" $
      it "agrees with (<*>)" $
        property $ \u v ->
          agree
            (fromDesc u *> fromDesc v)
            (pure (const id) <*> fromDesc u <*> fromDesc v)
    describe "(<*)" $
      it "agrees with (<*>)" $
        property $ \u v ->
          agree
            (fromDesc u <* fromDesc v)
            (pure const <*> fromDesc u <*> fromDesc v)

  describe "ParsecT Alternative instance" $ do
    describe "empty" $
      it "always fails" $
        property $ \s -> do
          let p = empty :: Parser ()
          prs p s `shouldFailWith` err 0 mempty
          prs' p s `failsLeaving` s

    describe "(<|>)" $ do
      context "with two strings" $ do
        context "stream begins with the first string" $
          it "parses the string" $
            property $ \(AB s0) (AB s1) (AB s) ->
              not (s1 `isPrefixOf` s0) ==> do
                let s' = s0 ++ s
                    p = chunk s0 <|> chunk s1
                prs p s' `shouldParse` s0
                prs' p s' `succeedsLeaving` s
        context "stream begins with the second string" $
          it "parses the string" $
            property $ \(AB s0) (AB s1) (AB s) ->
              let s' = s1 ++ s
                  p = string s0 <|> string s1
               in not (s0 `isPrefixOf` s') ==> do
                    prs p s' `shouldParse` s1
                    prs' p s' `succeedsLeaving` s
        context "when stream does not begin with either string" $
          it "signals correct error message" $
            property $ \(AB s0) (AB s1) (AB s) ->
              not (s0 `isPrefixOf` s) && not (s1 `isPrefixOf` s) ==> do
                let p = string s0 <|> string s1
                    z = take (max (length s0) (length s1)) s
                prs p s
                  `shouldFailWith` err
                    0
                    ( etoks s0
                        <> etoks s1
                        <> (if null s then ueof else utoks z)
                    )
      context "with two complex parsers" $ do
        context "when stream begins with matching character" $
          it "parses it" $
            property $ \a b ->
              a /= b ==> do
                let p = char a <|> (char b *> char a)
                    s = [a]
                prs p s `shouldParse` a
                prs' p s `succeedsLeaving` ""
        context "when stream begins with only one matching character" $
          it "signals correct parse error" $
            property $ \a b c ->
              a /= b && a /= c ==> do
                let p = char a <|> (char b *> char a)
                    s = [b, c]
                prs p s `shouldFailWith` err 1 (utok c <> etok a)
                prs' p s `failsLeaving` [c]
        context "when stream begins with not matching character" $
          it "signals correct parse error" $
            property $ \a b c ->
              a /= b && a /= c && b /= c ==> do
                let p = char a <|> (char b *> char a)
                    s = [c, b]
                prs p s `shouldFailWith` err 0 (utok c <> etok a <> etok b)
                prs' p s `failsLeaving` s
        context "when stream is empty" $
          it "signals correct parse error" $
            property $ \a b -> do
              let p = char a <|> (char b *> char a)
              prs p "" `shouldFailWith` err 0 (ueof <> etok a <> etok b)
      context "when testing associativity with try" $ do
        let a = try (char 'a' >> empty)
            b = void (char 'b')
            c = pure ()
            pLeftAssociative = ((a <|> b) <|> c) >> char 'd'
            pRightAssociative = (a <|> (b <|> c)) >> char 'd'
            e = err 0 (utok 'a' <> etok 'd' <> etok 'b')
            s = "aaa"
        context "left associative"
          $ it "fails with the right error"
          $ prs pLeftAssociative s `shouldFailWith` e
        context "right associative"
          $ it "fails with the right error"
          $ prs pRightAssociative s `shouldFailWith` e
      context "when a branch fails ahead of the alternation due to try" $ do
        context "when the other branch fails where the alternation started" $ do
          it "prefers the longest match" $ do
            let p = try (char 'a' >> char 'b') <|> char 'c'
            prs p "ad" `shouldFailWith` err 1 (utok 'd' <> etok 'b')
            prs' p "ad" `failsLeaving` "ad"
          it "keeps the expected items of the other branch as hints" $ do
            let p = try (char 'a' >> char 'b') <|> char 'c' <|> pure 'z'
            prs (p *> char 'e') "ad"
              `shouldFailWith` err 0 (utok 'a' <> etok 'c' <> etok 'e')
        context "when both branches fail ahead at the same offset" $
          it "prefers the longest match" $ do
            let p = try (char 'a' >> char 'b') <|> try (char 'a' >> char 'c')
            prs p "ad" `shouldFailWith` err 1 (utok 'd' <> etok 'b' <> etok 'c')
        context "when both branches fail ahead at different offsets" $
          it "prefers the longest match" $ do
            let p =
                  try (char 'a' >> char 'b')
                    <|> try (char 'a' >> char 'd' >> char 'e')
            prs p "adx" `shouldFailWith` err 2 (utok 'x' <> etok 'e')
      context "when the first branch fails further ahead than the second" $
        it "keeps the state of the first branch" $ do
          let p, q :: Parser Char
              p = (setOffset 5 *> empty) <|> empty
              q = (setOffset 5 *> empty) <|> (char 'a' *> char 'x')
          stateOffset (fst (prs' p "ab")) `shouldBe` 5
          stateOffset (fst (prs' q "ab")) `shouldBe` 5
      it "is associative no matter where the branches fail" $
        property $ \b1 b2 b3 -> do
          let p = altBranch b1
              q = altBranch b2
              r = altBranch b3
          prs ((p <|> q) <|> r) altBranchInput
            `shouldBe` prs (p <|> (q <|> r)) altBranchInput
      it "associativity of fold over alternatives should not matter" $ do
        let p = asum [empty, string ">>>", empty, return "foo"] <?> "bar"
            p' = bsum [empty, string ">>>", empty, return "foo"] <?> "bar"
            bsum = foldl (<|>) empty
            s = ">>"
        prs p s `shouldBe` prs p' s

    describe "many" $ do
      context "when stream begins with things argument of many parses" $
        it "they are parsed" $
          property $ \(NonNegative a) (NonNegative b) (NonNegative c) -> do
            let p = many (char 'a')
                s = abcRow a b c
            prs p s `shouldParse` replicate a 'a'
            prs' p s `succeedsLeaving` drop a s
      context "when stream does not begin with thing argument of many parses" $
        it "does nothing" $
          property $ \(NonNegative a) (NonNegative b) (NonNegative c) -> do
            let p = many (char 'd')
                s = abcRow a b c
            prs p s `shouldParse` ""
            prs' p s `succeedsLeaving` s
      context "when stream is empty" $
        it "succeeds parsing nothing" $
          do
            let p = many (char 'a')
            prs p "" `shouldParse` ""
      context "when there are two many combinators in a row that parse nothing" $
        it "accumulated hints are reflected in parse error" $
          do
            let p = many (char 'a') *> many (char 'b') *> eof
            prs p "c"
              `shouldFailWith` err
                0
                (utok 'c' <> etok 'a' <> etok 'b' <> eeof)
      context "when the argument parser succeeds without consuming" $
        it "is run nevertheless" $
          property $ \(NonNegative (Small n)) -> do
            let p = void . many $ do
                  x <- S.get
                  if x < n then S.modify (+ 1) else empty
                v :: S.State Integer (Either (ParseErrorBundle String Void) ())
                v = runParserT p "" ("" :: String)
            S.execState v 0 `shouldBe` n
      it "agrees with many of Control.Monad.Combinators" $
        property $ \d ->
          forAll (genInput d) $ \s ->
            runBounded A.many d s === runBounded many d s

    describe "some" $ do
      context "when stream begins with things argument of some parses" $
        it "they are parsed" $
          property $ \(Positive a) (NonNegative b) (NonNegative c) -> do
            let p = some (char 'a')
                s = abcRow a b c
            prs p s `shouldParse` replicate a 'a'
            prs' p s `succeedsLeaving` drop a s
      context "when stream does not begin with thing argument of some parses" $
        it "signals correct parse error" $
          property $ \(NonNegative a) (NonNegative b) (NonNegative c) -> do
            let p = some (char 'd')
                s = abcRow a b c ++ "g"
            prs p s `shouldFailWith` err 0 (utoks (take 1 s) <> etok 'd')
            prs' p s `failsLeaving` s
      context "when stream is empty" $
        it "signals correct parse error" $
          property $ \ch -> do
            let p = some (char ch)
            prs p "" `shouldFailWith` err 0 (ueof <> etok ch)
      it "agrees with some of Control.Monad.Combinators" $
        property $ \d ->
          forAll (genInput d) $ \s ->
            runBounded A.some d s === runBounded some d s
    context "optional" $ do
      context "when stream begins with that optional thing" $
        it "parses it" $
          property $ \a b -> do
            let p = optional (char a) <* char b
                s = [a, b]
            prs p s `shouldParse` Just a
            prs' p s `succeedsLeaving` ""
      context "when stream does not begin with that optional thing" $
        it "succeeds parsing nothing" $
          property $ \a b ->
            a /= b ==> do
              let p = optional (char a) <* char b
                  s = [b]
              prs p s `shouldParse` Nothing
              prs' p s `succeedsLeaving` ""
      context "when stream is empty" $
        it "succeeds parsing nothing" $
          property $ \a -> do
            let p = optional (char a)
            prs p "" `shouldParse` Nothing

  describe "ParsecT Monad instance" $ do
    it "satisfies left identity law" $
      property $ \x k ->
        agree (return x >>= fromDescK k) (fromDescK k x)
    it "satisfies right identity law" $
      property $ \m ->
        agree (fromDesc m >>= return) (fromDesc m)
    it "satisfies associativity law" $
      property $ \m k h ->
        agree
          ((fromDesc m >>= fromDescK k) >>= fromDescK h)
          (fromDesc m >>= (\x -> fromDescK k x >>= fromDescK h))
    it "fails signals correct parse error" $
      property $ \msg -> do
        let p = fail msg :: Parsec Void String ()
        prs p "" `shouldFailWith` errFancy 0 (fancy $ ErrorFail msg)
    it "pure is the same as return" $
      property $ \n ->
        prs (pure (n :: Int)) "" `shouldBe` prs (return n) ""
    it "(<*>) is the same as ap" $
      property $ \f u v ->
        agree (fromDescF f u <*> fromDesc v) (fromDescF f u `ap` fromDesc v)

  describe "ParsecT MonadFail instance" $
    describe "fail" $
      it "signals correct parse error" $
        property $ \s msg -> do
          let p = void (fail msg)
          prs p s `shouldFailWith` errFancy 0 (fancy $ ErrorFail msg)
          prs' p s `failsLeaving` s

  describe "ParsecT MonadIO instance" $
    it "liftIO works" $
      property $ \n -> do
        let p = liftIO (return n) :: ParsecT Void String IO Integer
        runParserT p "" "" `shouldReturn` Right n

  describe "ParsecT MonadFix instance" $
    it "withRange works" $
      do
        let withRange ::
              ( TraversableStream s,
                MonadParsec e s m,
                MonadFix m
              ) =>
              ((SourcePos, SourcePos) -> m a) ->
              m a
            withRange f = do
              p1 <- getSourcePos
              rec r <- f (p1, p2)
                  p2 <- getSourcePos
              return r
            p :: Parsec Void String (SourcePos, SourcePos)
            p = withRange $ \pp -> pp <$ string "ab"
        runParser p "" "abcd"
          `shouldBe` Right
            ( SourcePos "" (mkPos 1) (mkPos 1),
              SourcePos "" (mkPos 1) (mkPos 3)
            )

  describe "ParsecT MonadReader instance" $ do
    describe "ask" $ do
      it "returns correct value of context" $
        property $ \n -> do
          let p = ask :: ParsecT Void String (Reader Integer) Integer
          runReader (runParserT p "" "") n `shouldBe` Right n
      it "preserves hints" $
        property $ \a b (n :: Integer) ->
          a /= b ==> do
            let p :: ParsecT Void String (Reader Integer) Integer
                p = optional (char a) *> ask <* hidden eof
            runReader (runParserT p "" [b]) n
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "local" $ do
      it "modifies reader context correctly" $
        property $ \n k -> do
          let p =
                local (+ k) ask :: ParsecT Void String (Reader Integer) Integer
          runReader (runParserT p "" "") n `shouldBe` Right (n + k)
      it "preserves hints" $
        property $ \a b (n :: Integer) ->
          a /= b ==> do
            let p :: ParsecT Void String (Reader Integer) (Maybe Char)
                p = local (+ 1) (optional (char a)) <* hidden eof
            runReader (runParserT p "" [b]) n
              `shouldFailWith` err 0 (utok b <> etok a)

  describe "ParsecT MonadState instance" $ do
    describe "get" $ do
      it "returns correct state value" $
        property $ \n -> do
          let p = L.get :: ParsecT Void String (L.State Integer) Integer
          L.evalState (runParserT p "" "") n `shouldBe` Right n
      it "preserves hints" $
        property $ \a b (n :: Integer) ->
          a /= b ==> do
            let p :: ParsecT Void String (L.State Integer) Integer
                p = optional (char a) *> L.get <* hidden eof
            L.evalState (runParserT p "" [b]) n
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "put" $ do
      it "replaces state value" $
        property $ \a b -> do
          let p = L.put b :: ParsecT Void String (L.State Integer) ()
          L.execState (runParserT p "" "") a `shouldBe` b
      it "preserves hints" $
        property $ \a b (n :: Integer) (n' :: Integer) ->
          a /= b ==> do
            let p :: ParsecT Void String (L.State Integer) ()
                p = optional (char a) *> L.put n' <* hidden eof
            L.evalState (runParserT p "" [b]) n
              `shouldFailWith` err 0 (utok b <> etok a)

  describe "ParsecT MonadWriter instance" $ do
    describe "tell" $ do
      it "appends to the log" $
        property $ \w w' -> do
          let p :: ParsecT Void String (L.Writer [Integer]) ()
              p = tell w *> tell w'
          L.runWriter (runParserT p "" "") `shouldBe` (Right (), w ++ w')
      it "preserves hints" $
        property $ \a b (w :: [Integer]) ->
          a /= b ==> do
            let p :: ParsecT Void String (L.Writer [Integer]) ()
                p = optional (char a) *> tell w <* hidden eof
            fst (L.runWriter (runParserT p "" [b]))
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "listen" $ do
      it "returns the log of the inner parser" $
        property $ \a w w' -> do
          let p :: ParsecT Void String (L.Writer [Integer]) (Char, [Integer])
              p = tell w *> listen (tell w' *> char a)
          L.runWriter (runParserT p "" [a])
            `shouldBe` (Right (a, w'), w ++ w')
      it "reports parse errors of the inner parser" $
        property $ \a b c ->
          b /= c ==> do
            let p :: ParsecT Void String (L.Writer [Integer]) (Char, [Integer])
                p = listen (char a *> char b)
            fst (L.runWriter (runParserT p "" [a, c]))
              `shouldFailWith` err 1 (utok c <> etok b)
      it "preserves hints" $
        property $ \a b ->
          a /= b ==> do
            let p ::
                  ParsecT
                    Void
                    String
                    (L.Writer [Integer])
                    (Maybe Char, [Integer])
                p = listen (optional (char a)) <* hidden eof
            fst (L.runWriter (runParserT p "" [b]))
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "pass" $ do
      it "applies the function to the log of the inner parser" $
        property $ \a w w' -> do
          let p :: ParsecT Void String (L.Writer [Integer]) Char
              p = tell w *> pass ((,reverse) <$> (tell w' *> char a))
          L.runWriter (runParserT p "" [a])
            `shouldBe` (Right a, w ++ reverse w')
      it "leaves the log alone when the inner parser fails" $
        property $ \a b c w ->
          b /= c ==> do
            let p :: ParsecT Void String (L.Writer [Integer]) Char
                p = pass ((,reverse) <$> (tell w *> char a *> char b))
                (r, w') = L.runWriter (runParserT p "" [a, c])
            r `shouldFailWith` err 1 (utok c <> etok b)
            w' `shouldBe` w
      it "preserves hints" $
        property $ \a b ->
          a /= b ==> do
            let p :: ParsecT Void String (L.Writer [Integer]) (Maybe Char)
                p = pass ((,id) <$> optional (char a)) <* hidden eof
            fst (L.runWriter (runParserT p "" [b]))
              `shouldFailWith` err 0 (utok b <> etok a)

  describe "ParsecT MonadAccum instance" $ do
    describe "look" $ do
      it "returns accumulated value" $
        property $ \w -> do
          let p = look :: ParsecT Void String (Accum [Integer]) [Integer]
          evalAccum (runParserT p "" "") w `shouldBe` Right w
      it "preserves hints" $
        property $ \a b (w :: [Integer]) ->
          a /= b ==> do
            let p :: ParsecT Void String (Accum [Integer]) [Integer]
                p = optional (char a) *> look <* hidden eof
            evalAccum (runParserT p "" [b]) w
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "add" $ do
      it "appends to accumulated value" $
        property $ \w w' -> do
          let p :: ParsecT Void String (Accum [Integer]) [Integer]
              p = add w' *> look
          evalAccum (runParserT p "" "") w `shouldBe` Right (w <> w')
      it "preserves hints" $
        property $ \a b (w :: [Integer]) w' ->
          a /= b ==> do
            let p :: ParsecT Void String (Accum [Integer]) ()
                p = optional (char a) *> add w' <* hidden eof
            evalAccum (runParserT p "" [b]) w
              `shouldFailWith` err 0 (utok b <> etok a)

    describe "accum" $ do
      it "returns and appends to accumulated value" $
        property $ \w w' -> do
          let p :: ParsecT Void String (Accum [Integer]) ([Integer], [Integer])
              p = (,) <$> accum (,w') <*> look
          evalAccum (runParserT p "" "") w `shouldBe` Right (w, w <> w')
      it "preserves hints" $
        property $ \a b (w :: [Integer]) w' ->
          a /= b ==> do
            let p :: ParsecT Void String (Accum [Integer]) [Integer]
                p = optional (char a) *> accum (,w') <* hidden eof
            evalAccum (runParserT p "" [b]) w
              `shouldFailWith` err 0 (utok b <> etok a)

  describe "ParsecT MonadTrans instance" $
    it "runs the continuations once for every result of the list monad" $ do
      let p :: ParsecT Void String [] (Int, Char)
          p = label "pair" . try $ do
            x <- lift [1, 2, 3]
            (,) x <$> anySingle <|> empty
      runParserT p "" "ab" `shouldBe` (Right . (,'a') <$> [1, 2, 3])

  describe "ParsecT MonadCont instance" $
    describe "callCC" $
      it "works properly" $
        property $ \a b -> do
          let p ::
                ParsecT
                  Void
                  String
                  (Cont (Either (ParseErrorBundle String Void) Integer))
                  Integer
              p = callCC $ \e -> when (a > b) (e a) >> return b
          runCont (runParserT p "" "") id `shouldBe` Right (max a b)

  describe "parse errors in operations of the underlying monad" $ do
    describe "catchError" $
      describeLifted (`catchError` absurd) (either absurd id . runExcept)
    describe "callCC" $
      describeLifted (\p -> callCC (const p)) (`runCont` id)
    describe "mfix" $
      describeLifted (\p -> mfix (const p)) runIdentity

  describe "ParsecT MonadError instance" $ do
    describe "throwError" $
      it "throws the error" $
        property $ \a b -> do
          let p :: ParsecT Void String (Except Integer) Integer
              p = throwError a >> return b
          runExcept (runParserT p "" "") `shouldBe` Left a

    describe "catchError" $
      it "catches the error" $
        property $ \a b -> do
          let p :: ParsecT Void String (Except Integer) Integer
              p = (throwError a >> return b) `catchError` handler
              handler e = return (e + b)
          runExcept (runParserT p "" "") `shouldBe` Right (Right $ a + b)

  describe "primitive combinators" $ do
    describe "parseError" $ do
      it "immediately fails with given parse error" $
        property $ \st e -> do
          let p :: MonadParsec Void String m => m ()
              p = parseError e
          runParser' p st
            `shouldBe` (st, Left (mkBundle st (NE.singleton e)))
      it "adds hints to an error at the current offset" $ do
        let p :: MonadParsec Void String m => m ()
            p =
              char 'b'
                *> many (char 'x')
                *> parseError (err 1 (utok 'c' <> elabel "thing"))
        grs
          p
          "bc"
          (`shouldFailWith` err 1 (utok 'c' <> elabel "thing" <> etok 'x'))
      it "does not add hints to an error at another offset" $ do
        let p :: MonadParsec Void String m => m ()
            p =
              char 'b'
                *> many (char 'x')
                *> parseError (err 0 (utok 'b' <> elabel "thing"))
        grs p "bc" (`shouldFailWith` err 0 (utok 'b' <> elabel "thing"))

    describe "label" $ do
      context "when inner parser succeeds consuming input" $ do
        context "inner parser does not produce any hints" $
          it "collection of hints remains empty" $
            property $ \lbl a ->
              not (null lbl) ==> do
                let p :: MonadParsec Void String m => m Char
                    p = label lbl (char a) <* empty
                    s = [a]
                grs p s (`shouldFailWith` err 1 mempty)
                grs' p s (`failsLeaving` "")
        context "inner parser produces hints" $
          it "does not alter the hints" $
            property $ \lbl a ->
              not (null lbl) ==> do
                let p :: MonadParsec Void String m => m String
                    p = label lbl (many (char a)) <* empty
                    s = [a]
                grs p s (`shouldFailWith` err 1 (etok a))
                grs' p s (`failsLeaving` "")
      context "when inner parser consumes and fails" $
        it "reports parse error without modification" $
          property $ \lbl a b c ->
            not (null lbl) && b /= c ==> do
              let p :: MonadParsec Void String m => m Char
                  p = label lbl (char a *> char b)
                  s = [a, c]
              grs p s (`shouldFailWith` err 1 (utok c <> etok b))
              grs' p s (`failsLeaving` [c])
      context "when inner parser succeeds without consuming" $ do
        context "inner parser does not produce any hints" $
          it "collection of hints remains empty" $
            property $ \lbl a ->
              not (null lbl) ==> do
                let p :: MonadParsec Void String m => m Char
                    p = label lbl (return a) <* empty
                grs p "" (`shouldFailWith` err 0 mempty)
        context "inner parser produces hints" $
          it "replaces the last hint with given label" $
            property $ \lbl a ->
              not (null lbl) ==> do
                let p :: MonadParsec Void String m => m String
                    p = label lbl (many (char a)) <* empty
                grs p "" (`shouldFailWith` err 0 (elabel lbl))
      context "when inner parser fails without consuming" $ do
        it "is mentioned in parse error via its label" $
          property $ \lbl ->
            not (null lbl) ==> do
              let p :: MonadParsec Void String m => m ()
                  p = label lbl empty
              grs p "" (`shouldFailWith` err 0 (elabel lbl))
        it "is left as a hint when a backtracked branch failed further" $
          property $ \lbl a b c ->
            not (null lbl) && a /= c ==> do
              let p :: MonadParsec Void String m => m String
                  p = many (label lbl (try (char a *> char b) <|> char c))
              grs (p <* eof) [a] $
                (`shouldFailWith` err 0 (utok a <> elabel lbl <> eeof))
        context "when inner parser is composite with 2-hint sources" $
          it "both hint groups are replaced by the label" $
            property $ \lbl a b ->
              not (null lbl) && a /= b ==> do
                let p :: MonadParsec Void String m => m (Maybe Char)
                    p =
                      label lbl (optional (char a) *> optional (char b))
                        <* empty
                grs p "" (`shouldFailWith` err 0 (elabel lbl))
      context "when inner parser fails with a fancy error" $
        it "reports the error without modification" $
          property $ \lbl msg ->
            not (null lbl) ==> do
              let p :: MonadParsec Void String m => m ()
                  p = label lbl (fancyFailure (E.singleton (ErrorFail msg)))
              grs p "" (`shouldFailWith` errFancy 0 (fancy (ErrorFail msg)))
    describe "hidden" $ do
      context "when inner parser succeeds consuming input" $ do
        context "inner parser does not produce any hints" $
          it "collection of hints remains empty" $
            property $ \a -> do
              let p :: MonadParsec Void String m => m Char
                  p = hidden (char a) <* empty
                  s = [a]
              grs p s (`shouldFailWith` err 1 mempty)
              grs' p s (`failsLeaving` "")
        context "inner parser produces hints" $
          it "hides the parser in the error message" $
            property $ \a -> do
              let p :: MonadParsec Void String m => m String
                  p = hidden (many (char a)) <* empty
                  s = [a]
              grs p s (`shouldFailWith` err 1 mempty)
              grs' p s (`failsLeaving` "")
      context "when inner parser consumes and fails" $
        it "reports parse error without modification" $
          property $ \a b c ->
            b /= c ==> do
              let p :: MonadParsec Void String m => m Char
                  p = hidden (char a *> char b)
                  s = [a, c]
              grs p s (`shouldFailWith` err 1 (utok c <> etok b))
              grs' p s (`failsLeaving` [c])
      context "when inner parser succeeds without consuming" $ do
        context "inner parser does not produce any hints" $
          it "collection of hints remains empty" $
            property $ \a -> do
              let p :: MonadParsec Void String m => m Char
                  p = hidden (return a) <* empty
              grs p "" (`shouldFailWith` err 0 mempty)
        context "inner parser produces hints" $
          it "hides the parser in the error message" $
            property $ \a -> do
              let p :: MonadParsec Void String m => m String
                  p = hidden (many (char a)) <* empty
              grs p "" (`shouldFailWith` err 0 mempty)
      context "when inner parser fails without consuming" $
        it "hides the parser in the error message" $
          do
            let p :: MonadParsec Void String m => m ()
                p = hidden empty
            grs p "" (`shouldFailWith` err 0 mempty)

    describe "try" $ do
      context "when inner parser succeeds consuming" $
        it "try has no effect" $
          property $ \a -> do
            let p :: MonadParsec Void String m => m Char
                p = try (char a)
                s = [a]
            grs p s (`shouldParse` a)
            grs' p s (`succeedsLeaving` "")
      context "when inner parser fails consuming" $ do
        it "backtracks, it appears as if the parser has not consumed anything" $
          property $ \a b c ->
            b /= c ==> do
              let p :: MonadParsec Void String m => m Char
                  p = try (char a *> char b)
                  s = [a, c]
              grs p s (`shouldFailWith` err 1 (utok c <> etok b))
              grs' p s (`failsLeaving` s)
        it "hints from the inner parse error do not leak" $
          property $ \a b c ->
            b /= c ==> do
              let p :: MonadParsec Void String m => m (Maybe Char)
                  p = (optional . try) (char a *> char b) <* empty
                  s = [a, c]
              grs p s (`shouldFailWith` err 0 mempty)
              grs' p s (`failsLeaving` s)
      context "when inner parser succeeds without consuming" $
        it "try has no effect" $
          property $ \a -> do
            let p :: MonadParsec Void String m => m Char
                p = try (return a)
            grs p "" (`shouldParse` a)
      context "when inner parser fails without consuming" $
        it "try backtracks parser state anyway" $
          property $ \w -> do
            let p :: MonadParsec Void String m => m Char
                p = try (setTabWidth w *> empty)
            grs p "" (`shouldFailWith` err 0 mempty)
            grs' p "" ((`shouldBe` defaultTabWidth) . grabTabWidth)

    describe "lookAhead" $ do
      context "when inner parser succeeds consuming" $ do
        it "result is returned but parser state is not changed" $
          property $ \a w -> do
            let p :: MonadParsec Void String m => m Pos
                p = lookAhead (setTabWidth w *> char a) *> getTabWidth
                s = [a]
            grs p s (`shouldParse` defaultTabWidth)
            grs' p s (`succeedsLeaving` s)
        it "hints are not preserved" $
          property $ \a -> do
            let p :: MonadParsec Void String m => m String
                p = lookAhead (many (char a)) <* empty
                s = [a]
            grs p s (`shouldFailWith` err 0 mempty)
            grs' p s (`failsLeaving` s)
      context "when inner parser fails consuming" $
        it "error message is reported as usual" $
          property $ \a b c ->
            b /= c ==> do
              let p :: MonadParsec Void String m => m Char
                  p = lookAhead (char a *> char b)
                  s = [a, c]
              grs p s (`shouldFailWith` err 1 (utok c <> etok b))
              grs' p s (`failsLeaving` [c])
      context "when inner parser succeeds without consuming" $ do
        it "result is returned but parser state is not changed" $
          property $ \a w -> do
            let p :: MonadParsec Void String m => m Pos
                p = lookAhead (setTabWidth w *> char a) *> getTabWidth
                s = [a]
            grs p s (`shouldParse` defaultTabWidth)
            grs' p s (`succeedsLeaving` s)
        it "hints are not preserved" $
          property $ \a b ->
            a /= b ==> do
              let p :: MonadParsec Void String m => m String
                  p = lookAhead (many (char a)) <* empty
                  s = [b]
              grs p s (`shouldFailWith` err 0 mempty)
              grs' p s (`failsLeaving` s)
      context "when inner parser fails without consuming" $
        it "error message is reported as usual" $
          do
            let p :: MonadParsec Void String m => m Char
                p = lookAhead empty
            grs p "" (`shouldFailWith` err 0 mempty)

    describe "notFollowedBy" $ do
      context "when inner parser succeeds consuming" $
        it "signals correct parse error" $
          property $ \a w -> do
            let p :: MonadParsec Void String m => m ()
                p = notFollowedBy (setTabWidth w <* char a)
                s = [a]
            grs p s (`shouldFailWith` err 0 (utok a))
            grs' p s (`failsLeaving` s)
            grs' p s ((`shouldBe` defaultTabWidth) . grabTabWidth)
      context "when inner parser fails consuming" $ do
        it "succeeds without consuming" $
          property $ \a b c w ->
            b /= c ==> do
              let p :: MonadParsec Void String m => m ()
                  p = notFollowedBy (setTabWidth w *> char a *> char b)
                  s = [a, c]
              grs' p s (`succeedsLeaving` s)
              grs' p s ((`shouldBe` defaultTabWidth) . grabTabWidth)
        it "hints are not preserved" $
          property $ \a b ->
            a /= b ==> do
              let p :: MonadParsec Void String m => m ()
                  p = notFollowedBy (char b *> many (char a) <* char a) <* empty
                  s = [b, b]
              grs p s (`shouldFailWith` err 0 mempty)
              grs' p s (`failsLeaving` s)
      context "when inner parser succeeds without consuming" $
        it "signals correct parse error" $
          property $ \a w -> do
            let p :: MonadParsec Void String m => m ()
                p = notFollowedBy (setTabWidth w *> return a)
                s = [a]
            grs p s (`shouldFailWith` err 0 (utok a))
            grs' p s (`failsLeaving` s)
            grs' p s ((`shouldBe` defaultTabWidth) . grabTabWidth)
      context "when inner parser fails without consuming" $ do
        it "succeeds without consuming" $
          property $ \w -> do
            let p :: MonadParsec Void String m => m ()
                p = notFollowedBy (setTabWidth w *> empty)
            grs p "" (`shouldParse` ())
            grs' p "" ((`shouldBe` defaultTabWidth) . grabTabWidth)
        it "hints are not preserved" $
          property $ \a -> do
            let p :: MonadParsec Void String m => m ()
                p = notFollowedBy (many (char a) <* char a) <* empty
                s = ""
            grs p s (`shouldFailWith` err 0 mempty)
            grs' p s (`failsLeaving` s)

    describe "withRecovery" $ do
      context "when inner parser succeeds consuming" $
        it "the result is returned as usual" $
          property $ \a as -> do
            let p :: MonadParsec Void String m => m (Maybe Char)
                p = withRecovery (const $ return Nothing) (pure <$> char a)
                s = a : as
            grs p s (`shouldParse` Just a)
            grs' p s (`succeedsLeaving` as)
      context "when inner parser fails consuming" $ do
        context "when recovering parser succeeds consuming input" $ do
          it "its result is returned and position is advanced" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (\e -> Left e <$ string (c : as))
                        (Right <$> char a <* char b)
                    s = a : c : as
                grs p s (`shouldParse` Left (err 1 (utok c <> etok b)))
                grs' p s (`succeedsLeaving` "")
          it "hints are not preserved" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (\e -> Left e <$ string (c : as))
                        (Right <$> char a <* many (char b) <* char b)
                        <* empty
                    s = a : c : as
                grs p s (`shouldFailWith` err (length s) mempty)
                grs' p s (`failsLeaving` "")
        context "when recovering parser fails consuming input" $
          it "the original parse error (and state) is reported" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (\e -> Left e <$ char c <* empty)
                        (Right <$> char a <* char b)
                    s = a : c : as
                grs p s (`shouldFailWith` err 1 (utok c <> etok b))
                grs' p s (`failsLeaving` (c : as))
        context "when recovering parser succeeds without consuming" $ do
          it "its result is returned (and state)" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery (return . Left) (Right <$> char a <* char b)
                    s = a : c : as
                grs p s (`shouldParse` Left (err 1 (utok c <> etok b)))
                grs' p s (`succeedsLeaving` (c : as))
          it "original hints are preserved" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (return . Left)
                        (Right <$> char a <* many (char b) <* char b)
                        <* empty
                    s = a : c : as
                grs p s (`shouldFailWith` err 1 (etok b))
                grs' p s (`failsLeaving` (c : as))
          it "reports that input is consumed" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      ( withRecovery
                          (return . Left)
                          (Right <$> char a <* char b)
                          <* empty
                      )
                        <|> pure (Right a)
                    s = a : c : as
                grs p s (`shouldFailWith` err 1 (etok b))
                grs' p s (`failsLeaving` (c : as))
        context "when recovering parser fails without consuming" $
          it "the original parse error (and state) is reported" $
            property $ \a b c as ->
              b /= c ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (\e -> Left e <$ empty)
                        (Right <$> char a <* char b)
                    s = a : c : as
                grs p s (`shouldFailWith` err 1 (utok c <> etok b))
                grs' p s (`failsLeaving` (c : as))
      context "when inner parser succeeds without consuming" $
        it "the result is returned as usual" $
          property $ \a s -> do
            let p :: MonadParsec Void String m => m (Maybe Char)
                p = withRecovery (const $ return Nothing) (return a)
            grs p s (`shouldParse` a)
            grs' p s (`succeedsLeaving` s)
      context "when inner parser fails without consuming" $ do
        context "when recovering parser succeeds consuming input" $
          it "its result is returned and position is advanced" $
            property $ \a as -> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = withRecovery (\e -> Left e <$ string s) empty
                  s = a : as
              grs p s (`shouldParse` Left (err 0 mempty))
              grs' p s (`succeedsLeaving` "")
        context "when recovering parser fails consuming input" $
          it "the original parse error (and state) is reported" $
            property $ \a b as ->
              a /= b ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) Char)
                    p =
                      withRecovery
                        (\e -> Left e <$ char a <* char b <* empty)
                        (Right <$> empty)
                    s = a : as
                grs p s (`shouldFailWith` err 0 mempty)
                grs' p s (`failsLeaving` s)
        context "when recovering parser succeeds without consuming" $ do
          it "its result is returned (and state)" $
            property $ \s -> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = withRecovery (return . Left) empty
              grs p s (`shouldParse` Left (err 0 mempty))
              grs' p s (`succeedsLeaving` s)
          it "original hints are preserved" $
            property $ \a b as ->
              a /= b ==> do
                let p ::
                      MonadParsec Void String m =>
                      m (Either (ParseError String Void) String)
                    p =
                      withRecovery
                        (return . Left)
                        (Right <$> many (char a) <* empty)
                        <* empty
                    s = b : as
                grs p s (`shouldFailWith` err 0 (etok a))
                grs' p s (`failsLeaving` s)
        context "when recovering parser fails without consuming" $
          it "the original parse error (and state) is reported" $
            property $ \s -> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = withRecovery (\e -> Left e <$ empty) empty
              grs p s (`shouldFailWith` err 0 mempty)
              grs' p s (`failsLeaving` s)
      it "works in complex situations too" $
        property $ \(NonNegative a) (NonNegative b) (NonNegative c) -> do
          let p ::
                MonadParsec Void String m =>
                m (Either (ParseError String Void) String)
              p =
                let g = count' 1 3 . char
                 in v
                      <$> withRecovery (\e -> Left e <$ g 'b') (Right <$> g 'a')
                      <*> g 'c'
              v (Right x) y = Right (x ++ y)
              v (Left m) _ = Left m
              ma = if a < 3 then etok 'a' else mempty
              mb = if b < 3 then etok 'b' else mempty
              s = abcRow a b c
              f = flip shouldFailWith
              z = flip shouldParse
              r
                | a == 0 && b == 0 && c == 0 = f (err 0 (ueof <> etok 'a'))
                | a == 0 && b == 0 && c > 3 = f (err 0 (utok 'c' <> etok 'a'))
                | a == 0 && b == 0 = f (err 0 (utok 'c' <> etok 'a'))
                | a == 0 && b > 3 = f (err 3 (utok 'b' <> etok 'c'))
                | a == 0 && c == 0 = f (err b (ueof <> etok 'c' <> mb))
                | a == 0 && c > 3 = f (err (b + 3) (utok 'c' <> eeof))
                | a == 0 = z (Left (err 0 (utok 'b' <> etok 'a')))
                | a > 3 = f (err 3 (utok 'a' <> etok 'c'))
                | b == 0 && c == 0 = f (err a (ueof <> etok 'c' <> ma))
                | b == 0 && c > 3 = f (err (a + 3) (utok 'c' <> eeof))
                | b == 0 = z (Right s)
                | otherwise = f (err a (utok 'b' <> etok 'c' <> ma))
          grs (p <* eof) s r
      it "passes the hints of enclosing parsers to the recovering parser" $ do
        let p ::
              MonadParsec Void String m =>
              m (Either (ParseError String Void) Char)
            p =
              many (char 'x')
                *> withRecovery (return . Left) (Right <$> char 'a')
        grs
          p
          "b"
          (`shouldParse` Left (err 0 (utok 'b' <> etok 'a' <> etok 'x')))
      it "keeps the hints of the recovering parser" $ do
        let p :: MonadParsec Void String m => m Char
            p =
              withRecovery (const ('r' <$ some (char 'b'))) (char 'a')
                *> char 'c'
        grs p "bd" (`shouldFailWith` err 1 (utok 'd' <> etok 'b' <> etok 'c'))

    describe "observing" $ do
      context "when inner parser succeeds consuming" $
        it "returns its result in Right" $
          property $ \a as -> do
            let p ::
                  MonadParsec Void String m =>
                  m (Either (ParseError String Void) Char)
                p = observing (char a)
                s = a : as
            grs p s (`shouldParse` Right a)
            grs' p s (`succeedsLeaving` as)
      context "when inner parser fails consuming" $ do
        it "returns its parse error in Left preserving state" $
          property $ \a b c as ->
            b /= c ==> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = observing (char a *> char b)
                  s = a : c : as
              grs p s (`shouldParse` Left (err 1 (utok c <> etok b)))
              grs' p s (`succeedsLeaving` (c : as))
        it "does not create any hints" $
          property $ \a b c as ->
            b /= c ==> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = observing (char a *> char b) *> empty
                  s = a : c : as
              grs p s (`shouldFailWith` err 1 mempty)
              grs' p s (`failsLeaving` (c : as))
        it "does not keep the hints of the inner parser" $ do
          let p :: MonadParsec Void String m => m ()
              p = observing (char 'a' *> many (char 'x') *> char 'b') *> empty
          grs p "ac" (`shouldFailWith` err 1 mempty)
      context "when inner parser succeeds without consuming" $
        it "returns its result in Right" $
          property $ \a s -> do
            let p ::
                  MonadParsec Void String m =>
                  m (Either (ParseError String Void) Char)
                p = observing (return a)
            grs p s (`shouldParse` Right a)
            grs' p s (`succeedsLeaving` s)
      context "when inner parser fails without consuming" $ do
        it "returns its parse error in Left preserving state" $
          property $ \s -> do
            let p ::
                  MonadParsec Void String m =>
                  m (Either (ParseError String Void) ())
                p = observing empty
            grs p s (`shouldParse` Left (err 0 mempty))
            grs' p s (`succeedsLeaving` s)
        it "creates correct hints" $
          property $ \a b as ->
            a /= b ==> do
              let p ::
                    MonadParsec Void String m =>
                    m (Either (ParseError String Void) Char)
                  p = observing (char a) <* empty
                  s = b : as
              grs p s (`shouldFailWith` err 0 (etok a))
              grs' p s (`failsLeaving` (b : as))
        it "includes the hints of enclosing parsers in the error" $ do
          let p ::
                MonadParsec Void String m =>
                m (Either (ParseError String Void) Char)
              p = many (char 'x') *> observing (char 'a')
          grs
            p
            "b"
            (`shouldParse` Left (err 0 (utok 'b' <> etok 'a' <> etok 'x')))

    describe "eof" $ do
      context "when input stream is empty"
        $ it "succeeds"
        $ grs eof "" (`shouldParse` ())
      context "when input stream is not empty" $
        it "signals correct error message" $
          property $ \a as -> do
            let s = a : as
            grs eof s (`shouldFailWith` err 0 (utok a <> eeof))
            grs' eof s (`failsLeaving` s)

    describe "token" $ do
      let expected = E.singleton . Tokens . NE.singleton
          testChar a x = if a == x then Just x else Nothing
      context "when supplied predicate is satisfied" $
        it "succeeds" $
          property $ \a as -> do
            let p :: MonadParsec Void String m => m Char
                p = token (testChar a) (expected a)
                s = a : as
            grs p s (`shouldParse` a)
            grs' p s (`succeedsLeaving` as)
      context "when supplied predicate is not satisfied" $
        it "signals correct parse error" $
          property $ \a b as ->
            a /= b ==> do
              let p :: MonadParsec Void String m => m Char
                  p = token (testChar b) (expected b)
                  s = a : as
                  us = pure (Tokens $ NE.singleton a)
                  ps = E.singleton (Tokens $ NE.singleton b)
              grs p s (`shouldFailWith` TrivialError 0 us ps)
              grs' p s (`failsLeaving` s)
      context "when stream is empty" $
        it "signals correct parse error" $
          property $ \a -> do
            let p :: MonadParsec Void String m => m Char
                p = token (testChar a) ps
                us = pure EndOfInput
                ps = expected a
            grs p "" (`shouldFailWith` TrivialError 0 us ps)

    describe "tokens" $ do
      context "when stream is prefixed with given string" $
        it "parses the string" $
          property $ \str s -> do
            let p :: MonadParsec Void String m => m String
                p = tokens (==) str
                s' = str ++ s
            grs p s' (`shouldParse` str)
            grs' p s' (`succeedsLeaving` s)
      context "when stream is not prefixed with given string" $
        it "signals correct parse error" $
          property $ \(AB str) (AB s) ->
            not (str `isPrefixOf` s) ==> do
              let p :: MonadParsec Void String m => m String
                  p = tokens (==) str
                  z = take (length str) s
              grs p s (`shouldFailWith` err 0 (utoks z <> etoks str))
              grs' p s (`failsLeaving` s)
      context "when matching the empty string" $
        it "eok continuation is used" $
          property $ \str s -> do
            let p :: MonadParsec Void String m => m String
                p = (tokens (==) "" <* empty) <|> pure str
            grs p s (`shouldParse` str)
            grs' p s (`succeedsLeaving` s)

    describe "takeWhileP" $ do
      context "when stream is not empty" $
        it "consumes all matching tokens, zero or more" $
          property $ \s ->
            not (null s) ==> do
              let p :: MonadParsec Void String m => m String
                  p = takeWhileP Nothing isLetter
                  (z, zs) = DL.span isLetter s
              grs p s (`shouldParse` z)
              grs' p s (`succeedsLeaving` zs)
      context "when stream is empty" $
        it "succeeds returning empty chunk" $ do
          let p :: MonadParsec Void String m => m String
              p = takeWhileP Nothing isLetter
          grs p "" (`shouldParse` "")
          grs' p "" (`succeedsLeaving` "")
      context "with two takeWhileP in a row (testing hints)" $ do
        let p :: MonadParsec Void String m => m String
            p = do
              void $ takeWhileP (Just "foo") (== 'a')
              void $ takeWhileP (Just "bar") (== 'b')
              empty
        context "when the second one does not consume" $
          it "hints are combined properly" $ do
            let s = "aaa"
                pe = err 3 (elabel "foo" <> elabel "bar")
            grs p s (`shouldFailWith` pe)
            grs' p s (`failsLeaving` "")
        context "when the second one consumes" $
          it "only hints of the second one affect parse error" $ do
            let s = "aaabbb"
                pe = err 6 (elabel "bar")
            grs p s (`shouldFailWith` pe)
            grs' p s (`failsLeaving` "")
      context "without label (testing hints)" $
        it "there are no hints" $ do
          let p :: MonadParsec Void String m => m String
              p = takeWhileP Nothing (== 'a') <* empty
              s = "aaa"
          grs p s (`shouldFailWith` err 3 mempty)
          grs' p s (`failsLeaving` "")

    describe "takeWhile1P" $ do
      context "when stream is prefixed with matching tokens" $
        it "consumes the tokens" $
          property $ \s' -> do
            let p :: MonadParsec Void String m => m String
                p = takeWhile1P Nothing isLetter
                s = 'a' : s'
                (z, zs) = DL.span isLetter s
            grs p s (`shouldParse` z)
            grs' p s (`succeedsLeaving` zs)
      context "when stream is not prefixed with at least one matching token" $
        it "signals correct parse error" $
          property $ \s' -> do
            let p :: MonadParsec Void String m => m String
                p = takeWhile1P (Just "foo") isLetter
                s = '3' : s'
                pe = err 0 (utok '3' <> elabel "foo")
            grs p s (`shouldFailWith` pe)
            grs' p s (`failsLeaving` s)
      context "when stream is empty" $ do
        context "with label" $
          it "signals correct parse error" $ do
            let p :: MonadParsec Void String m => m String
                p = takeWhile1P (Just "foo") isLetter
                pe = err 0 (ueof <> elabel "foo")
            grs p "" (`shouldFailWith` pe)
            grs' p "" (`failsLeaving` "")
        context "without label" $
          it "signals correct parse error" $ do
            let p :: MonadParsec Void String m => m String
                p = takeWhile1P Nothing isLetter
                pe = err 0 ueof
            grs p "" (`shouldFailWith` pe)
            grs' p "" (`failsLeaving` "")
      context "with two takeWhile1P in a row (testing hints)" $ do
        let p :: MonadParsec Void String m => m String
            p = do
              void $ takeWhile1P (Just "foo") (== 'a')
              void $ takeWhile1P (Just "bar") (== 'b')
              empty
        context "when the second one does not consume" $
          it "hints are combined properly" $ do
            let s = "aaa"
                pe = err 3 (ueof <> elabel "foo" <> elabel "bar")
            grs p s (`shouldFailWith` pe)
            grs' p s (`failsLeaving` "")
        context "when the second one consumes" $
          it "only hints of the second one affect parse error" $ do
            let s = "aaabbb"
                pe = err 6 (elabel "bar")
            grs p s (`shouldFailWith` pe)
            grs' p s (`failsLeaving` "")
      context "without label (testing hints)" $
        it "there are no hints" $ do
          let p :: MonadParsec Void String m => m String
              p = takeWhile1P Nothing (== 'a') <* empty
              s = "aaa"
          grs p s (`shouldFailWith` err 3 mempty)
          grs' p s (`failsLeaving` "")

    describe "takeP" $ do
      context "when taking 0 tokens" $ do
        context "when stream is empty" $
          it "succeeds returning zero-length chunk" $ do
            let p :: MonadParsec Void String m => m String
                p = takeP Nothing 0
            grs p "" (`shouldParse` "")
        context "when stream is not empty" $
          it "succeeds returning zero-length chunk" $
            property $ \s ->
              not (null s) ==> do
                let p :: MonadParsec Void String m => m String
                    p = takeP Nothing 0
                grs p s (`shouldParse` "")
                grs' p s (`succeedsLeaving` s)
        it "does not consume input, so the next alternative is tried" $
          property $ \s -> do
            let p :: MonadParsec Void String m => m String
                p = (takeP Nothing 0 *> empty) <|> pure "alt"
            grs p s (`shouldParse` "alt")
      context "when taking <0 tokens" $ do
        context "when stream is empty" $
          it "succeeds returning zero-length chunk" $
            property $ \(Negative n) -> do
              let p :: MonadParsec Void String m => m String
                  p = takeP Nothing n
              grs p "" (`shouldParse` "")
        context "when stream is not empty" $
          it "succeeds returning zero-length chunk" $
            property $ \(Negative n) s ->
              not (null s) ==> do
                let p :: MonadParsec Void String m => m String
                    p = takeP Nothing n
                grs p s (`shouldParse` "")
                grs' p s (`succeedsLeaving` s)
        it "does not consume input, so the next alternative is tried" $
          property $ \(Negative n) s -> do
            let p :: MonadParsec Void String m => m String
                p = (takeP Nothing n *> empty) <|> pure "alt"
            grs p s (`shouldParse` "alt")
      context "when taking >0 tokens" $ do
        context "when stream is empty" $ do
          context "with label" $
            it "signals correct parse error" $
              property $ \(Positive n) -> do
                let p :: MonadParsec Void String m => m String
                    p = takeP (Just "foo") n
                    pe = err 0 (ueof <> elabel "foo")
                grs p "" (`shouldFailWith` pe)
                grs' p "" (`failsLeaving` "")
          context "without label" $
            it "signals correct parse error" $
              property $ \(Positive n) -> do
                let p :: MonadParsec Void String m => m String
                    p = takeP Nothing n
                    pe = err 0 ueof
                grs p "" (`shouldFailWith` pe)
        context "when stream has not enough tokens" $
          it "signals correct parse error" $
            property $ \(Positive n) s -> do
              let p :: MonadParsec Void String m => m String
                  p = takeP (Just "foo") n
                  m = length s
                  pe = err m (ueof <> elabel "foo")
              unless (length s < n && not (null s)) discard
              grs p s (`shouldFailWith` pe)
              grs' p s (`failsLeaving` s)
        context "when stream has enough tokens" $
          it "succeeds returning the extracted tokens" $
            property $ \(Positive n) s ->
              length s >= n ==> do
                let p :: MonadParsec Void String m => m String
                    p = takeP (Just "foo") n
                    (s0, s1) = splitAt n s
                grs p s (`shouldParse` s0)
                grs' p s (`succeedsLeaving` s1)
        it "consumes input, so the next alternative is not tried" $
          property $ \(Positive n) s ->
            length s >= n ==> do
              let p :: MonadParsec Void String m => m String
                  p = (takeP Nothing n *> empty) <|> pure "alt"
              grs p s (`shouldFailWith` err n mempty)
      context "when failing right after takeP (testing hints)" $
        it "there are no hints to influence the parse error" $
          property $ \(Positive n) s ->
            length s >= n ==> do
              let p :: MonadParsec Void String m => m String
                  p = takeP (Just "foo") n <* empty
                  pe = err n mempty
              grs p s (`shouldFailWith` pe)
              grs' p s (`failsLeaving` drop n s)

    describe "mkParsec" $ do
      it "enables defining new primitives" $ do
        -- This example lifts breakOn from text, although in order to reuse
        -- the machinery that we have here it parses String, hence
        -- conversions. The parser always succeeds.
        let breakOn end = mkParsec $ \s ->
              let (pre, post) = T.breakOn end (T.pack $ stateInput s)
               in Internal.Reply
                    ( s
                        { stateInput = T.unpack post,
                          stateOffset = stateOffset s + T.length pre
                        }
                    )
                    ( if T.null pre
                        then Internal.NotConsumed
                        else Internal.Consumed
                    )
                    (Internal.OK (T.unpack pre))
            p :: MonadParsec Void String m => m String
            p = breakOn "x"
        grs p "abxcd" (`shouldParse` "ab")
        grs' p "abxcd" (`succeedsLeaving` "xcd")
      it "respects the consumption that the primitive reports" $ do
        let reply ::
              MonadParsec Void String m =>
              Internal.Consumption ->
              Internal.Result String Void Char ->
              m Char
            reply c result = mkParsec $ \st -> Internal.Reply st c result
            failed = Internal.Error (err 0 mempty)
            p, q, r :: MonadParsec Void String m => m Char
            p = (reply Internal.NotConsumed failed <|> pure 'z') <* eof
            q = reply Internal.Consumed failed <|> pure 'z'
            r =
              (reply Internal.NotConsumed (Internal.OK 'x') *> empty)
                <|> pure 'z'
        grs p "" (`shouldParse` 'z')
        grs q "" (`shouldFailWith` err 0 mempty)
        grs r "" (`shouldParse` 'z')

  describe "signaling parse errors" $ do
    describe "failure" $
      it "signals correct parse error" $
        property $ \us ps -> do
          let p :: MonadParsec Void String m => m ()
              p = void (failure us ps)
          grs p "" (`shouldFailWith` TrivialError 0 us ps)

    describe "fancyFailure" $
      it "signals correct parse error" $
        property $ \xs -> do
          let p :: MonadParsec Void String m => m ()
              p = void (fancyFailure xs)
          grs p "" (`shouldFailWith` FancyError 0 xs)

    describe "unexpected" $
      it "signals correct parse error" $
        property $ \item -> do
          let p :: MonadParsec Void String m => m ()
              p = void (unexpected item)
          grs p "" (`shouldFailWith` TrivialError 0 (pure item) E.empty)

    describe "customFailure" $
      it "signals correct parse error" $
        property $ \n st -> do
          let p :: MonadParsec Int String m => m ()
              p = void (customFailure n)
              xs = E.singleton (ErrorCustom n)
          runParser p "" (stateInput st) `shouldFailWith` FancyError 0 xs
          runParser' p st `failsLeaving` stateInput st

    describe "region" $ do
      let f o' = \case
            TrivialError o us ps ->
              FancyError
                (max o o')
                (E.singleton . ErrorCustom $ maybe 0 (const 1) us + E.size ps)
            FancyError o xs ->
              FancyError
                (max o o')
                (E.singleton . ErrorCustom $ E.size xs)
      context "when inner parser succeeds" $ do
        it "delayed parse errors get updated correctly" $
          property $ \st es0 es1 es2 o' n -> do
            let p :: Parsec Int String Int
                p = do
                  forM_ (NE.reverse es0) registerParseError
                  region (f o') $
                    forM_ (NE.reverse es1) registerParseError
                  forM_ (NE.reverse es2) registerParseError
                  return n
                es = es2 <> fmap (f o') es1 <> es0
                st' =
                  st
                    { stateParseErrors = NE.toList es
                    }
            runParser' p st
              `shouldBe` ( st',
                           Left (mkBundle st es)
                         )
        it "adds its hints to those of enclosing parsers" $ do
          let p :: Parser ()
              p = many (char 'x') *> region id (optional (char 'a')) *> empty
          prs p "b" `shouldFailWith` err 0 (etok 'a' <> etok 'x')
      context "when inner parser fails" $ do
        it "delayed and normal parse errors get updated correctly" $
          property $ \st es0 es1 e o' -> do
            let p :: Parsec Int String ()
                p = do
                  forM_ (NE.reverse es0) registerParseError
                  region (f o') $ do
                    forM_ (NE.reverse es1) registerParseError
                    void (parseError e)
                es = fmap (f o') es1 <> es0
                st' =
                  st
                    { stateParseErrors = NE.toList es
                    }
            runParser' p st
              `shouldBe` ( st',
                           Left (mkBundle st (NE.singleton (f o' e) <> es))
                         )
        it "does not show the hints of enclosing parsers to the function" $ do
          let p :: Parsec Int String Char
              p = many (char 'x') *> region (f 0) (char 'a')
          parse p "" "b" `shouldFailWith` errFancy 0 (fancy (ErrorCustom 2))
        it "adds the hints of enclosing parsers to the processed error" $ do
          let relabel = \case
                TrivialError o us _ ->
                  TrivialError o us (E.singleton (Label (NE.fromList "thing")))
                e -> e
              p = many (char 'x') *> region relabel (char 'a')
          prs p "b"
            `shouldFailWith` err 0 (utok 'b' <> elabel "thing" <> etok 'x')
        it "does not add hints to an error moved to another offset" $ do
          let p :: MonadParsec Void String m => m Char
              p =
                char 'b'
                  *> many (char 'x')
                  *> region (setErrorOffset 0) (char 'a')
          grs p "bc" (`shouldFailWith` err 0 (utok 'c' <> etok 'a'))

    describe "registerParseError" $ do
      it "delays parse errors until the end of parsing" $
        property $ \st es -> do
          let p :: MonadParsec Void String m => m ()
              p = forM_ (NE.reverse es) registerParseError
              st' =
                st
                  { stateParseErrors = NE.toList es
                  }
          runParser' p st
            `shouldBe` ( st',
                         Left (mkBundle st es)
                       )

    describe "registerFailure" $
      it "signals correct parse error" $
        property $ \us ps -> do
          let p :: MonadParsec Void String m => m ()
              p = void (registerFailure us ps)
          grs p "" (`shouldFailWith` TrivialError 0 us ps)

    describe "registerFancyFailure" $
      it "signals correct parse error" $
        property $ \xs -> do
          let p :: MonadParsec Void String m => m ()
              p = void (registerFancyFailure xs)
          grs p "" (`shouldFailWith` FancyError 0 xs)

  describe "derivatives from primitive combinators" $ do
    -- NOTE 'single' is tested via 'char' in "Text.Megaparsec.Char" and
    -- "Text.Megaparsec.Byte".

    describe "anySingle" $ do
      let p :: MonadParsec Void String m => m Char
          p = anySingle
      context "when stream is not empty" $
        it "succeeds consuming next character in the stream" $
          property $ \ch s -> do
            let s' = ch : s
            grs p s' (`shouldParse` ch)
            grs' p s' (`succeedsLeaving` s)
      context "when stream is empty"
        $ it "signals correct parse error"
        $ grs p "" (`shouldFailWith` err 0 ueof)

    describe "anySingleBut" $ do
      context "when stream begins with the character specified as argument" $
        it "signals correct parse error" $
          property $ \ch s' -> do
            let p :: MonadParsec Void String m => m Char
                p = anySingleBut ch
                s = ch : s'
            grs p s (`shouldFailWith` err 0 (utok ch))
            grs' p s (`failsLeaving` s)
      context "when stream does not begin with the character specified as argument" $
        it "parses first character in the stream" $
          property $ \ch ch' s ->
            ch /= ch' ==> do
              let p :: MonadParsec Void String m => m Char
                  p = anySingleBut ch
                  s' = ch' : s
              grs p s' (`shouldParse` ch')
              grs' p s' (`succeedsLeaving` s)
      context "when stream is empty"
        $ it "signals correct parse error"
        $ grs (anySingleBut 'a') "" (`shouldFailWith` err 0 ueof)

    describe "oneOf" $ do
      context "when stream begins with one of specified characters" $
        it "parses the character" $
          property $ \(NonEmpty chs) (NonNegative n) s -> do
            let ch = chs !! (n `rem` length chs)
                s' = ch : s
            grs (oneOf chs) s' (`shouldParse` ch)
            grs' (oneOf chs) s' (`succeedsLeaving` s)
      context "when stream does not begin with any of specified characters" $
        it "signals correct parse error" $
          property $ \(AB chs') (AB ch) s -> do
            let chs = filter (/= ch) chs'
                s' = ch : s
            grs (oneOf chs) s' (`shouldFailWith` err 0 (utok ch))
            grs' (oneOf chs) s' (`failsLeaving` s')
      context "when stream is empty" $
        it "signals correct parse error" $
          property $ \chs ->
            grs (oneOf (chs :: String)) "" (`shouldFailWith` err 0 ueof)

    describe "noneOf" $ do
      context "when stream does not begin with any of specified characters" $
        it "parses the character" $
          property $ \(AB chs') (AB ch) s -> do
            let chs = filter (/= ch) chs'
                s' = ch : s
            grs (noneOf chs) s' (`shouldParse` ch)
            grs' (noneOf chs) s' (`succeedsLeaving` s)
      context "when stream begins with one of specified characters" $
        it "signals correct parse error" $
          property $ \(NonEmpty chs) (NonNegative n) s -> do
            let ch = chs !! (n `rem` length chs)
                s' = ch : s
            grs (noneOf chs) s' (`shouldFailWith` err 0 (utok ch))
            grs' (noneOf chs) s' (`failsLeaving` s')
      context "when stream is empty" $
        it "signals correct parse error" $
          property $ \chs ->
            grs (noneOf (chs :: String)) "" (`shouldFailWith` err 0 ueof)

    -- NOTE 'chunk' is tested via 'string' in "Text.Megaparsec.Char" and
    -- "Text.Megaparsec.Byte".

    describe "match" $
      it "return consumed tokens along with the result" $
        property $ \str -> do
          let p = match (string str)
          prs p str `shouldParse` (str, str)
          prs' p str `succeedsLeaving` ""

    describe "takeRest" $
      it "returns rest of the input" $
        property $ \st@State{..} -> do
          let p :: Parser String
              p = takeRest
              st' =
                st
                  { stateInput = [],
                    stateOffset = stateOffset + length stateInput,
                    statePosState = statePosState
                  }
          runParser' p st `shouldBe` (st', Right stateInput)

    describe "atEnd" $ do
      let p, p' :: Parser Bool
          p = atEnd
          p' = p <* empty
      context "when stream is empty" $ do
        it "returns True" $
          prs p "" `shouldParse` True
        it "does not produce hints" $
          prs p' "" `shouldFailWith` err 0 mempty
      context "when stream is not empty" $ do
        it "returns False" $
          property $ \s ->
            not (null s) ==> do
              prs p s `shouldParse` False
              prs' p s `succeedsLeaving` s
        it "does not produce hints" $
          property $ \s ->
            not (null s) ==> do
              prs p' s `shouldFailWith` err 0 mempty
              prs' p' s `failsLeaving` s

  describe "combinators for manipulating parser state" $ do
    describe "setInput and getInput" $
      it "sets input and gets it back" $
        property $ \s -> do
          let p = do
                st0 <- getInput
                guard (null st0)
                setInput s
                result <- string s
                st1 <- getInput
                guard (null st1)
                return result
          prs p "" `shouldParse` s

    describe "getSourcePos" $
      it "sets position and gets it back" $
        property $ \st -> do
          let p :: Parser SourcePos
              p = getSourcePos
              pst' = snd $ reachOffset (stateOffset st) (statePosState st)
              spos = pstateSourcePos pst'
          runParser' p st `shouldBe` (st{statePosState = pst'}, Right spos)

    describe "getEndPos" $
      it "returns the same position as getSourcePos for characters" $
        property $ \st -> do
          let p :: Parser (SourcePos, SourcePos)
              p = (,) <$> getEndPos <*> getSourcePos
          case runParser' p st of
            (_, Right (end, start)) -> end `shouldBe` start
            (_, Left _) -> expectationFailure "the parser fails"

    describe "setOffset and getOffset" $
      it "sets number of processed tokens and gets it back" $
        property $ \o -> do
          let p = setOffset o >> getOffset
          prs p "" `shouldParse` o

    describe "setParserState and getParserState" $
      it "sets parser state and gets it back" $
        property $ \s1 s2 -> do
          let p :: MonadParsec Void String m => m (State String Void)
              p = do
                st <- getParserState
                guard (st == initialState "" s)
                setParserState s1
                updateParserState (f s2)
                getParserState <* setInput ""
              f (State s1' o pst de1 hs) (State s2' _ _ de2 _) =
                State (max s1' s2') o pst (de1 <> de2) hs
              s = ""
          grs p s (`shouldParse` f s2 s1)

  describe "running a parser" $ do
    describe "parseMaybe" $
      it "returns result on success and Nothing on failure" $
        property $ \s s' -> do
          let p = string s' :: Parser String
          parseMaybe p s
            `shouldBe` if s == s' then Just s else Nothing

    describe "runParser'" $
      it "works" $
        property $ \st s -> do
          let p = string s
          runParser' p st `shouldBe` emulateStrParsing st s

    describe "runParserT'" $
      it "works" $
        property $ \st s -> do
          let p = string s
          runIdentity (runParserT' p st) `shouldBe` emulateStrParsing st s

    describe "parseTest" $ do
      context "when the parser succeeds"
        $ it "prints the result"
        $ captureHandle stdout (parseTest (char 'a' :: Parser Char) "ab")
          `shouldReturn` "'a'\n"
      context "when the parser fails"
        $ it "prints the parse error"
        $ captureHandle stdout (parseTest (char 'a' :: Parser Char) "b")
          `shouldReturn` "1:1:\n  |\n1 | b\n  | ^\nunexpected 'b'\nexpecting 'a'\n"

    describe "withParsecT" $ do
      it "preserves the hints of an inner parser that consumes nothing" $
        parse
          ( Internal.withParsecT (* 2) (optional (char 'a')) <* empty ::
              Parsec Int String (Maybe Char)
          )
          ""
          "b"
          `shouldFailWith` err 0 (etok 'a')
      it "passes results and consumption of the inner parser through" $ do
        let p :: Parsec Int String Char
            p = Internal.withParsecT (* 2) (char 'a')
        let (st, r) = runParser' p (initialState "" "ab")
        (stateInput st, stateOffset st, r) `shouldBe` ("b", 1, Right 'a')
        parse (p <|> pure 'z') "" "b" `shouldBe` Right 'z'
        let q :: Parsec Int String Char
            q = Internal.withParsecT (* 2) (char 'a' *> char 'b')
        parse (q <|> pure 'z') "" "ac"
          `shouldFailWith` err 1 (utok 'c' <> etok 'b')
      it "maps the parse error of the inner parser" $
        parse
          (Internal.withParsecT (* 2) (customFailure 3) :: Parsec Int String ())
          ""
          ""
          `shouldFailWith` errFancy 0 (fancy (ErrorCustom 6))
      it "maps only the delayed parse errors of the inner parser" $ do
        let p :: Parsec Int String ()
            p = do
              registerFancyFailure (E.singleton (ErrorCustom 1))
              Internal.withParsecT (* 2) $
                registerFancyFailure (E.singleton (ErrorCustom 3))
        either (Just . bundleErrors) (const Nothing) (parse p "" "")
          `shouldBe` Just
            ( errFancy 0 (fancy (ErrorCustom 6))
                NE.:| [errFancy 0 (fancy (ErrorCustom 1))]
            )

  describe "MonadParsec instance of ReaderT" $ do
    describe "try" $
      it "generally works" $
        property $ \pre ch1 ch2 -> do
          let s1 = pre : [ch1]
              s2 = pre : [ch2]
              getS1 = asks fst
              getS2 = asks snd
              p = try (g =<< getS1) <|> (g =<< getS2)
              g = sequence . fmap char
              s = [pre]
          prs (runReaderT p (s1, s2)) s
            `shouldFailWith` err 1 (ueof <> etok ch1 <> etok ch2)

    describe "notFollowedBy" $
      it "generally works" $
        property $ \(NonNegative a) (NonNegative b) (NonNegative c) -> do
          let p = many (char =<< ask) <* notFollowedBy eof <* many anySingle
              s = abcRow a b c
          if b > 0 || c > 0
            then prs (runReaderT p 'a') s `shouldParse` replicate a 'a'
            else
              prs (runReaderT p 'a') s
                `shouldFailWith` err a (ueof <> etok 'a')

  describe "MonadParsec instance of lazy StateT" $
    describeStateT L.runStateT

  describe "MonadParsec instance of strict StateT" $
    describeStateT S.runStateT

  describe "MonadParsec instance of lazy WriterT" $
    describeWriterT L.runWriterT

  describe "MonadParsec instance of strict WriterT" $
    describeWriterT S.runWriterT

  describe "MonadParsec instance of CPS WriterT" $
    describeWriterT C.runWriterT

  describe "MonadParsec instance of lazy RWST" $
    describeRWST L.runRWST

  describe "MonadParsec instance of strict RWST" $
    describeRWST S.runRWST

  describe "MonadParsec instance of CPS RWST" $
    describeRWST C.runRWST

  describe "generated parsers" $ do
    it "advance the offset by the number of tokens they consume" $
      property $ \d ->
        forAll (genInput d) $ \s -> do
          let Internal.Reply st _ _ = runDesc d s
              o = stateOffset st
          stateInput st `shouldBe` drop o s
          length (stateInput st) `shouldBe` length s - o
    it "report consumption if and only if they advance the offset" $
      checkCoverage . property $ \d ->
        forAll (genInput d) $ \s ->
          let Internal.Reply st consumption result = runDesc d s
              o = stateOffset st
              consumed = case consumption of
                Internal.Consumed -> True
                Internal.NotConsumed -> False
              failed = case result of
                Internal.OK _ -> False
                Internal.Error _ -> True
              delayed = not (null (stateParseErrors st))
           in cover 5 (consumed && failed) "fail after consuming"
                . cover 10 (consumed && not failed) "succeed consuming"
                . cover 10 (0 < o && o < length s) "stop partway"
                . cover 4 delayed "delay errors"
                $ consumed === (o > 0)
    it "behave the same in every monad transformer" $
      property $ \d ->
        forAll (genInput d) $ \s ->
          grs' (fromDesc d) s (`shouldBe` prs' (fromDesc d) s)
    it "behave the same on every stream" $
      property $ \d ->
        forAll (genInput d) $ \s ->
          forAll (splits s) $ \chunks -> do
            let text = T.pack s
                lazy = TL.fromChunks (T.pack <$> chunks)
                expected = outcome d s
            conjoin
              [ counterexample name (r === expected)
              | (name, r) <-
                  [ ("Text", outcome d text),
                    ("lazy Text", outcome d lazy),
                    ("Seq", outcome d (Seq.fromList s))
                  ]
              ]

----------------------------------------------------------------------------
-- Helpers

instance ShowErrorComponent Int where
  showErrorComponent = show

emulateStrParsing ::
  State String Void ->
  String ->
  (State String Void, Either (ParseErrorBundle String Void) String)
emulateStrParsing st@(State i o pst de _) s =
  if s == take l i
    then
      ( State (drop l i) (o + l) pst de E.empty,
        Right s
      )
    else
      ( st,
        Left . mkBundle st . NE.singleton $
          err o (etoks s <> utoks (take l i))
      )
  where
    l = length s

-- | A description of a branch of an alternation, used for testing the
-- associativity of ('<|>'). Every branch fails on 'altBranchInput', but
-- depending on the constructor it fails either exactly where the
-- alternation started or ahead of that position, which is the interesting
-- case because it can only happen due to 'try'.
data AltBranch
  = -- | Fail without consuming input
    AltAt Char
  | -- | Fail one token ahead, but backtrack
    AltAhead Char
  deriving (Eq, Show)

instance Arbitrary AltBranch where
  arbitrary = do
    f <- elements [AltAt, AltAhead]
    -- Neither 'a' nor 'd' so that the branch is guaranteed to fail on
    -- 'altBranchInput'.
    f <$> elements "bcexyz"

-- | The input on which the parsers produced by 'altBranch' are supposed to
-- be run.
altBranchInput :: String
altBranchInput = "ad"

-- | Turn an 'AltBranch' into a parser that fails on 'altBranchInput'.
altBranch :: AltBranch -> Parser Char
altBranch = \case
  AltAt c -> char c
  AltAhead c -> try (char 'a' >> char c)

-- | Tests of how an operation of the underlying monad that runs a parser
-- reports its parse errors.
describeLifted ::
  Monad m =>
  -- | The operation
  (ParsecT Void String m Char -> ParsecT Void String m Char) ->
  -- | How to run the underlying monad
  (m (Either (ParseErrorBundle String Void) Char) -> Either (ParseErrorBundle String Void) Char) ->
  Spec
describeLifted f run = do
  it "keeps the next alternative from running after consuming input" $
    run (runParserT (f (char 'a' *> char 'b') <|> pure 'z') "" "ac")
      `shouldFailWith` err 1 (utok 'c' <> etok 'b')
  it "lets the next alternative run without consuming input" $
    run (runParserT (f (char 'a') <|> char 'b') "" "b") `shouldParse` 'b'
  it "preserves hints" $
    run
      ( runParserT
          (f (fromMaybe 'z' <$> optional (char 'a')) <* hidden eof)
          ""
          "b"
      )
      `shouldFailWith` err 0 (utok 'b' <> etok 'a')

-- | Tests of the 'MonadParsec' instance of a state monad transformer.
describeStateT ::
  (MonadParsec Void String m, MonadState Integer m) =>
  -- | How to run the transformer given the initial state
  (forall a. m a -> Integer -> Parser (a, Integer)) ->
  Spec
describeStateT run = do
  describe "(<|>)" $
    it "generally works" $
      property $ \n -> do
        let p =
              put n
                >> ((modify (* 2) >> void (string "xxx")) <|> return ())
                >> get
        prs (fst <$> run p 0) "" `shouldParse` n
  describe "lookAhead" $
    it "generally works" $
      property $ \n -> do
        let p = put n >> lookAhead (modify (* 2) >> eof) >> get
        prs (fst <$> run p 0) "" `shouldParse` n
  describe "notFollowedBy" $
    it "generally works" $
      property $ \n -> do
        let p = do
              put n
              let notEof = notFollowedBy (modify (* 2) >> eof)
              some (try (anySingle <* notEof)) <* char 'x'
        prs (run p 0) "abx" `shouldParse` ("ab", n)
  describe "observing" $ do
    context "when inner parser succeeds" $
      it "can affect state" $
        property $ \m n -> do
          let p = put m >> observing (modify (+ n))
          prs (snd <$> run p 0) "" `shouldParse` (m + n)
    context "when inner parser fails" $
      it "cannot affect state" $
        property $ \m n -> do
          let p = put m >> observing (modify (+ n) <* empty)
          prs (snd <$> run p 0) "" `shouldParse` m

-- | Tests of the 'MonadParsec' instance of a writer monad transformer.
describeWriterT ::
  (MonadParsec Void String m, MonadWriter String m) =>
  -- | How to run the transformer
  (forall a. m a -> Parser (a, String)) ->
  Spec
describeWriterT run = do
  it "generally works" $
    property $ \pre post -> do
      let loggedLetter = letterChar >>= \x -> tell [x] >> return x
          loggedEof = eof >> tell "EOF"
          p = do
            tell pre
            cs <-
              censor (fmap toUpper) $
                some (try (loggedLetter <* notFollowedBy loggedEof))
            tell post
            void loggedLetter
            return cs
      prs (run p) "abx" `shouldParse` ("ab", pre ++ "AB" ++ post ++ "x")
  describe "lookAhead" $
    it "discards what writer tells inside it" $
      property $ \w -> do
        let p = lookAhead (tell [w])
        prs (run p) "" `shouldParse` ((), "")
  describe "notFollowedBy" $
    it "discards what writer tells inside it" $
      property $ \w -> do
        let p = notFollowedBy (tell [w] <* char 'a')
        prs (run p) "" `shouldParse` ((), "")
  describe "observing" $ do
    context "when inner parser succeeds" $
      it "can affect log" $
        property $ \w -> do
          let p = observing (tell w)
          prs (snd <$> run p) "" `shouldParse` w
    context "when inner parser fails" $
      it "cannot affect log" $
        property $ \w -> do
          let p = observing (tell w <* empty)
          prs (snd <$> run p) "" `shouldParse` ""

-- | Tests of the 'MonadParsec' instance of a reader-writer-state monad
-- transformer.
describeRWST ::
  (MonadParsec Void String m, MonadRWS Int [Int] Int m) =>
  -- | How to run the transformer given the context and the initial state
  (forall a. m a -> Int -> Int -> Parser (a, Int, [Int])) ->
  Spec
describeRWST run = do
  describe "label" $
    it "allows to access reader context and state inside it" $
      property $ \r s -> do
        let p = label "a" ((,) <$> ask <*> get)
        prs (run p r s) "" `shouldParse` ((r, s), s, [])
  describe "try" $
    it "allows to access reader context and state inside it" $
      property $ \r s -> do
        let p = try ((,) <$> ask <*> get)
        prs (run p r s) "" `shouldParse` ((r, s), s, [])
  describe "lookAhead" $ do
    it "allows to access reader context and state inside it" $
      property $ \r s -> do
        let p = lookAhead ((,) <$> ask <*> get)
        prs (run p r s) "" `shouldParse` ((r, s), s, [])
    it "discards what writer tells inside it" $
      property $ \w -> do
        let p = lookAhead (tell [w])
        prs (run p 0 0) "" `shouldParse` ((), 0, [])
    it "does not allow to influence state outside it" $
      property $ \s0 s1 ->
        (s0 /= s1) ==> do
          let p = lookAhead (put s1)
          prs (run p 0 s0) "" `shouldParse` ((), s0, [])
  describe "notFollowedBy" $ do
    it "discards what writer tells inside it" $
      property $ \w -> do
        let p = notFollowedBy (tell [w] <* char 'a')
        prs (run p 0 0) "" `shouldParse` ((), 0, [])
    it "does not allow to influence state outside it" $
      property $ \s0 s1 ->
        (s0 /= s1) ==> do
          let p = notFollowedBy (put s1 <* char 'a')
          prs (run p 0 s0) "" `shouldParse` ((), s0, [])
  describe "withRecovery" $ do
    it "allows main parser to access reader context and state inside it" $
      property $ \r s -> do
        let p = withRecovery (const empty) ((,) <$> ask <*> get)
        prs (run p r s) "" `shouldParse` ((r, s), s, [])
    it "allows recovering parser to access reader context and state inside it" $
      property $ \r s -> do
        let p = withRecovery (\_ -> (,) <$> ask <*> get) empty
        prs (run p r s) "" `shouldParse` ((r, s), s, [])
  describe "observing" $ do
    it "allows to access reader context and state inside it" $
      property $ \r s -> do
        let p = observing ((,) <$> ask <*> get)
        prs (run p r s) "" `shouldParse` (Right (r, s), s, [])
    context "when the inner parser fails" $
      it "backtracks state" $
        property $ \r s0 s1 ->
          (s0 /= s1) ==> do
            let p = observing (put s1 <* empty)
            prs (run p r s0) ""
              `shouldParse` (Left (err 0 mempty), s0, [])

-- | A description of a parser that, depending on the input, may succeed or
-- fail, with or without consuming input, and may leave hints.
data ParserDesc
  = DPure Int
  | DChar Char
  | DOptional Char
  | DMany Char
  | DChunk String
  | DChunk' String
  | DTakeWhile Char
  | DTakeWhile1 Char
  | DTakeP Int
  | DEof
  | DEmpty
  | DFail
  | DTry ParserDesc
  | DLookAhead ParserDesc
  | DNotFollowedBy ParserDesc
  | DLabel ParserDesc
  | DHidden ParserDesc
  | DObserving ParserDesc
  | DRecovery ParserDesc
  | DSeq ParserDesc ParserDesc
  | DAlt ParserDesc ParserDesc
  deriving (Show)

instance Arbitrary ParserDesc where
  arbitrary = sized go
    where
      go n =
        frequency
          [ (3, oneof leaves),
            (n, frequency (nodes (go (n `div` 2))))
          ]
      leaves =
        [ DPure <$> arbitrary,
          DChar <$> c,
          DOptional <$> c,
          DMany <$> c,
          DChunk <$> cs,
          DChunk' <$> cs,
          DTakeWhile <$> c,
          DTakeWhile1 <$> c,
          DTakeP <$> choose (0, 2),
          pure DEof,
          pure DEmpty,
          pure DFail
        ]
      nodes d =
        [ (1, DTry <$> d),
          (1, DLookAhead <$> d),
          (1, DNotFollowedBy <$> d),
          (1, DLabel <$> d),
          (1, DHidden <$> d),
          (1, DObserving <$> d),
          (1, DRecovery <$> d),
          (6, DSeq <$> d <*> d),
          (3, DAlt <$> d <*> d)
        ]
      c = genChar
      cs = choose (0, 3) >>= (`vectorOf` c)
  shrink = \case
    DTry d -> [d]
    DLookAhead d -> [d]
    DNotFollowedBy d -> [d]
    DLabel d -> [d]
    DHidden d -> [d]
    DObserving d -> [d]
    DRecovery d -> [d]
    DSeq d0 d1 -> [d0, d1]
    DAlt d0 d1 -> [d0, d1]
    _ -> []

-- | Interpret a 'ParserDesc' in any monad and for any stream of 'Char's.
fromDesc ::
  forall s m.
  (MonadParsec Void s m, Token s ~ Char) =>
  ParserDesc ->
  m Int
fromDesc = go
  where
    go = \case
      DPure n -> pure n
      DChar c -> fromEnum <$> char c
      DOptional c -> maybe 0 fromEnum <$> optional (char c)
      DMany c -> length <$> many (char c)
      DChunk x -> len <$> chunk (tokensToChunk @s x)
      DChunk' x -> len <$> string' (tokensToChunk @s x)
      DTakeWhile c -> len <$> takeWhileP (Just ("many " ++ [c])) (== c)
      DTakeWhile1 c -> len <$> takeWhile1P (Just ("some " ++ [c])) (== c)
      DTakeP n -> len <$> takeP (Just "any") n
      DEof -> 0 <$ eof
      DEmpty -> empty
      DFail -> fancyFailure (E.singleton (ErrorFail "fail"))
      DTry d -> try (go d)
      DLookAhead d -> lookAhead (go d)
      DNotFollowedBy d -> 0 <$ notFollowedBy (go d)
      DLabel d -> label "label" (go d)
      DHidden d -> hidden (go d)
      DObserving d -> either (const (-1)) id <$> observing (go d)
      DRecovery d -> withRecovery (\e -> -1 <$ registerParseError e) (go d)
      DSeq d0 d1 -> (+) <$> go d0 <*> go d1
      DAlt d0 d1 -> go d0 <|> go d1
    len = chunkLength @s

-- | Characters that generated parsers match, including those that affect
-- how parse errors are rendered.
genChar :: Gen Char
genChar = frequency [(3, elements "ab"), (1, elements "\n\t")]

-- | Generate an input for a 'ParserDesc': mostly one that the parser may
-- accept, cut short, changed in one place, or extended, and sometimes a
-- random one.
genInput :: ParserDesc -> Gen String
genInput d =
  frequency
    [ (1, randomInput),
      (4, accepted d >>= perturb)
    ]
  where
    inputChar = frequency [(8, genChar), (1, pure 'A')]
    randomInput = scaleDown (listOf inputChar)
    perturb x =
      oneof
        [ pure x,
          (`take` x) <$> choose (0, length x),
          (x ++) <$> randomInput,
          do
            i <- choose (0, length x)
            c <- inputChar
            pure (take i x ++ c : drop (i + 1) x)
        ]
    accepted = \case
      DPure _ -> pure ""
      DChar c -> pure [c]
      DOptional c -> elements ["", [c]]
      DMany c -> (`replicate` c) <$> choose (0, 3)
      DChunk x -> pure x
      DChunk' x -> traverse (\c -> elements [c, toUpper c]) x
      DTakeWhile c -> (`replicate` c) <$> choose (0, 3)
      DTakeWhile1 c -> (`replicate` c) <$> choose (1, 3)
      DTakeP n -> vectorOf n inputChar
      DEof -> pure ""
      DEmpty -> pure ""
      DFail -> pure ""
      DTry d' -> accepted d'
      DLookAhead d' -> accepted d'
      DNotFollowedBy _ -> pure ""
      DLabel d' -> accepted d'
      DHidden d' -> accepted d'
      DObserving d' -> accepted d'
      DRecovery d' -> accepted d'
      DSeq d0 d1 -> (++) <$> accepted d0 <*> accepted d1
      DAlt d0 d1 -> oneof [accepted d0, accepted d1]

-- | Run a 'ParserDesc' on a 'String' and return the 'Internal.Reply'.
runDesc :: ParserDesc -> String -> Internal.Reply Void String Int
runDesc d = runIdentity . Internal.runParsecT (fromDesc d) . initialState ""

-- | Run a 'ParserDesc' and describe the outcome in terms that do not depend
-- on the type of the stream: the final offset with its line and position,
-- the rest of the input, and the result with parse errors pretty-printed.
outcome ::
  forall s.
  (VisualStream s, TraversableStream s, Token s ~ Char) =>
  ParserDesc ->
  s ->
  (Int, Maybe String, SourcePos, String, Either String Int)
outcome d s =
  ( stateOffset st,
    line,
    pstateSourcePos pst,
    chunkToTokens @s (fst (takeWhile_ (const True) (stateInput st))),
    first errorBundlePretty r
  )
  where
    (st, r) = runParser' (fromDesc d) (initialState "" s)
    (line, pst) = reachOffset (stateOffset st) (statePosState st)

-- | Split a list into chunks of random lengths.
splits :: [a] -> Gen [[a]]
splits [] = pure []
splits xs = do
  n <- choose (1, length xs)
  (take n xs :) <$> splits (drop n xs)

-- | Run a combinator such as 'many' on a 'ParserDesc' that may run three
-- times at most, followed by 'eof' so that hints show in parse errors.
runBounded ::
  ( ParsecT Void String (S.State Int) Int ->
    ParsecT Void String (S.State Int) [Int]
  ) ->
  ParserDesc ->
  String ->
  ((State String Void, Either (ParseErrorBundle String Void) [Int]), Int)
runBounded f d s =
  S.runState (runParserT' (f p <* eof) (initialState "" s)) 0
  where
    p = do
      n <- get
      if n < 3 then put (n + 1) *> fromDesc d else empty

-- | Interpret a 'ParserDesc' as a parser of a function of its result.
fromDescF :: Fun (Int, Int) Int -> ParserDesc -> Parser (Int -> Int)
fromDescF f d = applyFun2 f <$> fromDesc d

-- | Interpret a function to 'ParserDesc' as a parser continuation.
fromDescK :: Fun Int ParserDesc -> Int -> Parser Int
fromDescK k = fromDesc . applyFun k

-- | Interpret a 'ParserDesc' as a parser of a singleton list.
listP :: ParserDesc -> Parser [Int]
listP = fmap pure . fromDesc

-- | Check that two parsers agree on the final state and the result,
-- including parse errors, for inputs over a small alphabet.
agree :: (Eq a, Show a) => Parser a -> Parser a -> Property
agree p q =
  forAll (scaleDown (listOf (elements "ab"))) $ \s ->
    prs' p s === prs' q s

mkBundle ::
  State s e ->
  NE.NonEmpty (ParseError s e) ->
  ParseErrorBundle s e
mkBundle s es =
  ParseErrorBundle
    { bundleErrors = NE.sortWith errorOffset es,
      bundlePosState = statePosState s
    }

grabTabWidth :: (State a e, b) -> Pos
grabTabWidth = pstateTabWidth . statePosState . fst
