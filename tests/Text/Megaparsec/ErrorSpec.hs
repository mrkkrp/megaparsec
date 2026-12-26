{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module Text.Megaparsec.ErrorSpec (spec) where

import Control.Exception (Exception (..), evaluate)
import Data.ByteString qualified as B
import Data.Functor.Identity
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as E
import Data.Text.Lazy qualified as TL
import Data.Void
import Test.Hspec
import Test.QuickCheck

import Test.Hspec.Megaparsec.AdHoc ()
import Text.Megaparsec
import Text.Megaparsec.Error.Builder
import Text.Megaparsec.State (initialPosState)

spec :: Spec
spec = do
  describe "Semigroup instance of ParseError" $
    it "associativity" $
      property $ \x y z ->
        (x <> y) <> z === (x <> (y <> z) :: PE)

  describe "Monoid instance of ParseError" $ do
    it "left identity" $
      property $ \x ->
        mempty <> x === (x :: PE)
    it "right identity" $
      property $ \x ->
        x <> mempty === (x :: PE)
    it "associativity" $
      property $ \x y z ->
        (x <> y) <> z === (x <> (y <> z) :: PE)

  describe "error merging with (<>)" $ do
    it "selects greater offset" $
      property $ \x y ->
        errorOffset (x <> y :: PE) === max (errorOffset x) (errorOffset y)
    context "when combining two trivial parse errors at the same position" $
      it "merges their unexpected and expected items" $
        do
          let n Nothing Nothing = Nothing
              n (Just x) Nothing = Just x
              n Nothing (Just y) = Just y
              n (Just x) (Just y) = Just (max x y)
          property $ \pos us0 ps0 us1 ps1 ->
            TrivialError pos us0 ps0 <> TrivialError pos us1 ps1
              `shouldBe` (TrivialError pos (n us0 us1) (E.union ps0 ps1) :: PE)
    context "when combining two fancy parse errors at the same position" $
      it "merges their custom items" $
        property $ \pos xs0 xs1 ->
          FancyError pos xs0 <> FancyError pos xs1
            `shouldBe` (FancyError pos (E.union xs0 xs1) :: PE)
    context "when combining trivial error with fancy error" $ do
      it "fancy has precedence (left)" $
        property $ \pos us ps xs ->
          FancyError pos xs <> TrivialError pos us ps
            `shouldBe` (FancyError pos xs :: PE)
      it "fancy has precedence (right)" $
        property $ \pos us ps xs ->
          TrivialError pos us ps <> FancyError pos xs
            `shouldBe` (FancyError pos xs :: PE)

  describe "mapParseError" $ do
    it "maps custom components of fancy errors" $
      mapParseError
        (* 2)
        ( FancyError 1 (E.fromList [ErrorCustom 3, ErrorFail "x"]) ::
            ParseError String Int
        )
        `shouldBe` FancyError 1 (E.fromList [ErrorCustom 6, ErrorFail "x"])
    it "leaves trivial errors unchanged" $
      property $ \o us ps ->
        mapParseError (* 2) (TrivialError o us ps :: ParseError String Int)
          `shouldBe` TrivialError o us ps

  describe "setErrorOffset" $ do
    it "sets the offset" $
      property $ \o (e :: PE) ->
        errorOffset (setErrorOffset o e) === o
    it "changes nothing else" $
      property $ \(e :: PE) ->
        setErrorOffset (errorOffset e) e === e

  describe "attachSourcePos" $
    it "attaches the positions correctly" $
      property $ \xs' s -> do
        let xs = sort $ getSmall . getPositive <$> xs'
            pst = initialPosState "" (s :: String)
            pst' =
              if null xs
                then pst
                else reachOffsetNoLine (last xs) pst
            rs = f <$> xs
            f x = (x, pstateSourcePos (reachOffsetNoLine x pst))
        attachSourcePos id (xs :: [Int]) pst `shouldBe` (rs, pst')

  describe "errorBundlePretty" $ do
    it "shows empty line correctly" $ do
      let s = "" :: String
      mkBundlePE s (mempty :: PE)
        `shouldBe` "1:1:\n  |\n1 | <empty line>\n  | ^\nunknown parse error\n"
    it "shows position on first line correctly" $ do
      let s = "abc" :: String
          pe = err 1 (utok 'b' <> etok 'd') :: PE
      mkBundlePE s pe
        `shouldBe` "1:2:\n  |\n1 | abc\n  |  ^\nunexpected 'b'\nexpecting 'd'\n"
    it "skips to second line correctly" $ do
      let s = "one\ntwo\n" :: String
          pe = err 4 (utok 't' <> etok 'x') :: PE
      mkBundlePE s pe
        `shouldBe` "2:1:\n  |\n2 | two\n  | ^\nunexpected 't'\nexpecting 'x'\n"
    it "shows position on 1000 line correctly" $ do
      let s = replicate 999 '\n' ++ "abc"
          pe = err 999 (utok 'a' <> etok 'd') :: PE
      mkBundlePE s pe
        `shouldBe` "1000:1:\n     |\n1000 | abc\n     | ^\nunexpected 'a'\nexpecting 'd'\n"
    it "shows offending line in the presence of tabs correctly" $ do
      let s = "\tsomething" :: String
          pe = err 1 (utok 's' <> etok 'x') :: PE
      mkBundlePE s pe
        `shouldBe` "1:9:\n  |\n1 |         something\n  |         ^\nunexpected 's'\nexpecting 'x'\n"
    it "shows offending line in the presence of zero-width characters correctly (issue #572)" $ do
      let s = "abc\SOHdef\SOHghi" :: String
          pe = err 4 (utok 'd' <> etok 'x') :: PE
      mkBundlePE s pe
        `shouldBe` "1:4:\n  |\n1 | abc\SOHdef\SOHghi\n  |    ^\nunexpected 'd'\nexpecting 'x'\n"
    it "expands tabs after wide characters to the same width as the column count" $ do
      let s = "日本\tx" :: String
          pe = err 3 (utok 'x' <> etok 'd') :: PE
      mkBundlePE s pe
        `shouldBe` "1:9:\n  |\n1 | 日本    x\n  |         ^\nunexpected 'x'\nexpecting 'd'\n"
    it "expands tabs after zero-width characters to the same width as the column count" $ do
      let s = "\SOH\SOH\tx" :: String
          pe = err 3 (utok 'x' <> etok 'd') :: PE
      mkBundlePE s pe
        `shouldBe` "1:9:\n  |\n1 | \SOH\SOH        x\n  |         ^\nunexpected 'x'\nexpecting 'd'\n"
    it "shows position marker for byte streams with zero-width bytes" $ do
      let s = B.pack (replicate 8 0xad ++ [0x78]) -- soft hyphens and 'x'
          pe = err 8 (utok 0x78 <> etok 0x64) :: ParseError B.ByteString Void
      mkBundlePE s pe
        `shouldBe` "1:1:\n  |\n1 | \173\173\173\173\173\173\173\173x\n  | ^\nunexpected 'x'\nexpecting 'd'\n"
    it "shows position marker for newline errors at end of line" $ do
      let s = "abc\n" :: String
          pe = err 3 (utok '\n' <> elabel "end of line") :: PE
      mkBundlePE s pe
        `shouldBe` "1:4:\n  |\n1 | abc\n  |    ^\nunexpected newline\nexpecting end of line\n"
    it "shows position marker for other control characters at end of line" $ do
      let s = "xyz\r" :: String
          pe = err 3 (utok '\r' <> etok 'a') :: PE
      mkBundlePE s pe
        `shouldBe` "1:4:\n  |\n1 | xyz\r\n  |    ^\nunexpected carriage return\nexpecting 'a'\n"
    it "uses continuous highlighting properly (trivial)" $ do
      let s = "\tfoobar" :: String
          pe = err 1 (utoks "foo" <> utoks "rar") :: PE
      mkBundlePE s pe
        `shouldBe` "1:9:\n  |\n1 |         foobar\n  |         ^^^\nunexpected \"rar\"\n"
    it "uses continuous highlighting properly (fancy)" $ do
      let s = "\tfoobar" :: String
          pe =
            errFancy
              1
              (fancy $ ErrorCustom (CustomErr 5)) ::
              ParseError String CustomErr
      mkBundlePE s pe
        `shouldBe` "1:9:\n  |\n1 |         foobar\n  |         ^^^^^\ncustom thing\n"
    it "underlines a custom component over a tab up to the tab stop" $ do
      let pe = errFancy 0 (fancy $ ErrorCustom (CustomErr 3))
      mkBundlePE ("a\tbc" :: String) pe
        `shouldBe` "1:1:\n  |\n1 | a       bc\n  | ^^^^^^^^^\ncustom thing\n"
    it "underlines a custom component over wide characters" $ do
      let pe = errFancy 0 (fancy $ ErrorCustom (CustomErr 2))
      mkBundlePE ("구구 이면" :: String) pe
        `shouldBe` "1:1:\n  |\n1 | 구구 이면\n  | ^^^^\ncustom thing\n"
    it "underlines a custom component on several lines to the end of the line" $ do
      let pe = errFancy 1 (fancy $ ErrorCustom (CustomErr 5))
      mkBundlePE ("abc\ndef" :: String) pe
        `shouldBe` "1:2:\n  |\n1 | abc\n  |  ^^^\ncustom thing\n"
    it "adjusts continuous highlighting so it doesn't get too long" $ do
      let s = "foobar\n" :: String
          pe = err 4 (utoks "foobar" <> etoks "foobar") :: PE
      mkBundlePE s pe
        `shouldBe` "1:5:\n  |\n1 | foobar\n  |     ^^^\nunexpected \"foobar\"\nexpecting \"foobar\"\n"
    context "stream of insufficient size is provided in the bundle" $
      it "handles the situation reasonably" $
        do
          let s = "" :: String
              pe = err 3 (ueof <> etok 'x') :: PE
          mkBundlePE s pe
            `shouldBe` "1:1:\n  |\n1 | <empty line>\n  | ^\nunexpected end of input\nexpecting 'x'\n"
    -- In these cases the offending line does not include the part of the
    -- line that precedes the starting column, so it is shorter than the
    -- reported column suggests and the marker ends up past its end. That is
    -- still more helpful than omitting the marker.
    context "starting column in bundle is greater than 1" $ do
      context "and less than parse error column" $
        it "is rendered correctly" $
          do
            let pe = err 5 (utok 'o' <> etok 'x') :: PE
                pst =
                  (initialPosState "" ("foo" :: String))
                    { pstateOffset = 4,
                      pstateSourcePos = SourcePos "" pos1 (mkPos 5)
                    }
                bundle = ParseErrorBundle (pe :| []) pst
            errorBundlePretty bundle
              `shouldBe` "1:6:\n  |\n1 | foo\n  |      ^\nunexpected 'o'\nexpecting 'x'\n"
      context "and greater than parse error column" $
        it "is rendered correctly" $
          do
            let pe = err 5 (utok 'o' <> etok 'x') :: PE
                pst =
                  (initialPosState "" ("foo" :: String))
                    { pstateOffset = 9,
                      pstateSourcePos = SourcePos "" pos1 (mkPos 10)
                    }
                bundle = ParseErrorBundle (pe :| []) pst
            errorBundlePretty bundle
              `shouldBe` "1:10:\n  |\n1 | foo\n  |          ^\nunexpected 'o'\nexpecting 'x'\n"
    it "takes tab width into account correctly" $
      property $ \w' i' -> do
        let w = unPos w'
            i = unPos i' `rem` (w * 2)
            as = replicate i 'a'
            s = "\t" ++ as ++ "\tb" :: String
            pe = err (2 + i) (utok 'b' <> etok 'x') :: PE
            pst = (initialPosState "" s){pstateTabWidth = w'}
            bundle = ParseErrorBundle (pe :| []) pst
            secondTabApparentWidth = w - (i `rem` w)
            errColumn = w + i + secondTabApparentWidth
        errorBundlePretty bundle
          `shouldBe` ( "1:"
                         ++ show (errColumn + 1)
                         ++ ":\n  |\n1 | "
                         ++ replicate w ' '
                         ++ as
                         ++ replicate secondTabApparentWidth ' '
                         ++ "b"
                         ++ "\n  | "
                         ++ replicate errColumn ' '
                         ++ "^\nunexpected 'b'\nexpecting 'x'\n"
                     )
    context "in the presence of wide characters" $ do
      it "calculates column positions correctly" $ do
        let s = "구구 이면" :: String
            pe = err 2 (ulabel "space" <> etok '이') :: PE
        mkBundlePE s pe
          `shouldBe` "1:5:\n  |\n1 | 구구 이면\n  |     ^\nunexpected space\nexpecting '이'\n"
      it "uses continuous highlighting" $ do
        let s = "구구 이면" :: String
            pe = err 3 (utok '이' <> etok '구') :: PE
        mkBundlePE s pe
          `shouldBe` "1:6:\n  |\n1 | 구구 이면\n  |      ^^\nunexpected '이'\nexpecting '구'\n"
    it "displays multi-error bundle correctly" $ do
      let s = "something\ngood\n" :: String
          pe0 = err 2 (utok 'm' <> etok 'x') :: PE
          pe1 = err 10 (utok 'g' <> etok 'y') :: PE
          bundle = ParseErrorBundle (pe0 :| [pe1]) (initialPosState "" s)
      errorBundlePretty bundle
        `shouldBe` "1:3:\n  |\n1 | something\n  |   ^\nunexpected 'm'\nexpecting 'x'\n\n2:1:\n  |\n2 | good\n  | ^\nunexpected 'g'\nexpecting 'y'\n"
    it "underlines an unexpected tab up to the next tab stop" $
      mkBundlePE ("\tb" :: String) (err 0 (utok '\t' <> etok 'a') :: PE)
        `shouldBe` "1:1:\n  |\n1 |         b\n  | ^^^^^^^^\nunexpected tab\nexpecting 'a'\n"
    it "underlines unexpected tokens up to and including a newline" $
      mkBundlePE
        ("ab\ncd" :: String)
        (err 0 (utoks "ab\n" <> etoks "x") :: PE)
        `shouldBe` "1:1:\n  |\n1 | ab\n  | ^^^\nunexpected \"ab<newline>\"\nexpecting 'x'\n"
    it "shows failures from fail" $
      mkBundlePE ("abc" :: String) (errFancy 1 (fancy (ErrorFail "oops")) :: PE)
        `shouldBe` "1:2:\n  |\n1 | abc\n  |  ^\noops\n"
    it "shows strict and lazy Text the same way as String" $
      property $ \s (pe :: PE) ->
        forAll (choose (0, TL.length s)) $ \o -> do
          let pe' = setErrorOffset (fromIntegral o) pe
              str = mkBundlePE (TL.unpack s) pe'
          mkBundlePE (TL.toStrict s) (retype pe') `shouldBe` str
          mkBundlePE s (retype pe') `shouldBe` str

  describe "errorBundlePrettyWith" $
    it "passes the line and the position of each error to the formatter" $ do
      let pe0 = err 1 (utok 'b' <> etok 'd') :: PE
          pe1 = err 5 (utok 'g' <> etok 'y') :: PE
          pst = initialPosState "foo.hs" ("abc\ngood\n" :: String)
          format ml pos _ = sourcePosPretty pos ++ " " ++ show ml ++ "\n"
      errorBundlePrettyWith format (ParseErrorBundle (pe0 :| [pe1]) pst)
        `shouldBe` "foo.hs:1:2 Just \"abc\"\nfoo.hs:2:2 Just \"good\"\n"

  describe "parseErrorPretty" $ do
    it "shows unknown ParseError correctly" $
      parseErrorPretty (mempty :: PE)
        `shouldBe` "offset=0:\nunknown parse error\n"
    it "result always ends with a newline" $
      property $ \x ->
        parseErrorPretty (x :: PE) `shouldSatisfy` ("\n" `isSuffixOf`)
    it "result contains representation of offset" $
      property (contains (Identity . errorOffset) show)
    it "result contains unexpected/expected items" $ do
      let e = err 0 (utoks "foo" <> etoks "bar" <> etoks "baz") :: PE
      parseErrorPretty e
        `shouldBe` "offset=0:\nunexpected \"foo\"\nexpecting \"bar\" or \"baz\"\n"
    it "result contains representation of custom items" $ do
      let e = errFancy 0 (fancy (ErrorFail "Ooops!")) :: PE
      parseErrorPretty e `shouldBe` "offset=0:\nOoops!\n"
    it "several fancy errors look not so bad" $ do
      let pe :: PE
          pe =
            errFancy 0 $
              mempty <> fancy (ErrorFail "foo") <> fancy (ErrorFail "bar")
      parseErrorPretty pe `shouldBe` "offset=0:\nbar\nfoo\n"

  describe "parseErrorTextPretty" $ do
    it "shows expected indentation among expected items" $ do
      let pe :: PE
          pe = err 0 (utok 'a' <> etok 'b' <> eindentEQ 3)
      parseErrorTextPretty pe
        `shouldBe` "unexpected 'a'\nexpecting 'b' or indentation equal to 3\n"
    it "merges expected indentations into one item" $ do
      let pe :: PE
          pe =
            err 0 $
              utok 'a'
                <> etok 'b'
                <> eindentEQ 1
                <> eindentEQ 5
                <> eindentGT 9
                <> eindentEQ 9
                <> eindentGT 12
                <> eindentEQ 12
      parseErrorTextPretty pe
        `shouldBe` "unexpected 'a'\nexpecting 'b' or indentation equal to 1, 5, or at least 9\n"
    it "omits equal indentations implied by a greater one" $ do
      let pe :: PE
          pe = err 0 (utok 'a' <> eindentEQ 2 <> eindentGT 3 <> eindentEQ 5)
      parseErrorTextPretty pe
        `shouldBe` "unexpected 'a'\nexpecting indentation equal to 2 or greater than 3\n"
    it "lists equal indentations" $ do
      let pe :: PE
          pe = err 0 (utok 'a' <> eindentEQ 1 <> eindentEQ 5)
      parseErrorTextPretty pe
        `shouldBe` "unexpected 'a'\nexpecting indentation equal to 1 or 5\n"
    it "shows trivial unknown ParseError correctly" $
      parseErrorTextPretty (mempty :: PE)
        `shouldBe` "unknown parse error\n"
    it "shows fancy unknown ParseError correctly" $
      parseErrorTextPretty (FancyError 0 E.empty :: PE)
        `shouldBe` "unknown fancy parse error\n"
    it "result always ends with a newline" $
      property $ \x ->
        parseErrorTextPretty (x :: PE)
          `shouldSatisfy` ("\n" `isSuffixOf`)

  describe "errorBundlePrettyForGhcPreProcessors" $
    it "indents every line of the messages by one space" $ do
      let pe0 = err 1 (utok 'b' <> etok 'd') :: PE
          pe1 = errFancy 5 (fancy (ErrorFail "oops")) :: PE
          pst = initialPosState "foo.hs" ("abc\ngood\n" :: String)
      errorBundlePrettyForGhcPreProcessors (ParseErrorBundle (pe0 :| [pe1]) pst)
        `shouldBe` "foo.hs:1:2: unexpected 'b'\n expecting 'd'\nfoo.hs:2:2: oops\n"

  describe "displayException" $ do
    it "produces the same result as parseErrorPretty" $
      property $ \x ->
        displayException x `shouldBe` parseErrorPretty (x :: PE)
    it "produces the same result as errorBundlePretty for bundles" $
      property $ \s (pe :: PE) -> do
        let b = ParseErrorBundle (pe :| []) (initialPosState "" (s :: String))
        displayException b `shouldBe` errorBundlePretty b

  describe "ulabel"
    $ it "rejects the empty label"
    $ evaluate (ulabel "" :: ET String) `shouldThrow` anyErrorCall

  describe "elabel"
    $ it "rejects the empty label"
    $ evaluate (elabel "" :: ET String) `shouldThrow` anyErrorCall

----------------------------------------------------------------------------
-- Helpers

-- | A custom error component to test continuous highlighting for custom
-- components.
newtype CustomErr = CustomErr Int
  deriving (Eq, Ord, Show)

instance ShowErrorComponent CustomErr where
  showErrorComponent _ = "custom thing"
  errorComponentLen (CustomErr n) = n

type PE = ParseError String Void

contains :: Foldable t => (PE -> t a) -> (a -> String) -> PE -> Property
contains g r e = property (all f (g e))
  where
    rendered = parseErrorPretty e
    f x = r x `isInfixOf` rendered

-- | Change the type of stream of a parse error between streams of 'Char'.
retype :: Token s ~ Char => PE -> ParseError s Void
retype (TrivialError o us ps) = TrivialError o us ps
retype (FancyError o xs) = FancyError o xs

-- | Render a parse error in the given input with 'errorBundlePretty'.
mkBundlePE ::
  ( VisualStream s,
    TraversableStream s,
    ShowErrorComponent e
  ) =>
  s ->
  ParseError s e ->
  String
mkBundlePE s e =
  errorBundlePretty (ParseErrorBundle (e :| []) (initialPosState "" s))
