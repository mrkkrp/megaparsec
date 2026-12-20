{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Bench.Program (benchmarks) where

import Control.DeepSeq
import Control.Monad.Combinators.Expr
import Data.ByteString qualified as B
import Data.Char (chr, digitToInt, isAlphaNum, isLetter)
import Data.List (intercalate)
import Data.List qualified
import Data.List.NonEmpty qualified as NE
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.Byte qualified as B
import Text.Megaparsec.Byte.Lexer qualified as BL
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L
import Text.Megaparsec.Layout qualified as Layout

-- | Parsers of complete languages, which measure how the parts of the
-- library work together.
benchmarks :: Group
benchmarks =
  group
    "program"
    [ accepting "JSON" json (T.pack (jsonDocument 200)),
      reporting "JSON failure" json (T.pack brokenJsonDocument),
      accepting "CSV" csv (utf8 csvDocument),
      accepting "log" logEntries (utf8 logDocument),
      accepting
        "expressions"
        (many expression)
        (T.pack expressionsDocument),
      accepting "indentation" (Layout.block tree) (T.pack treeDocument),
      reporting
        "indentation failure"
        (Layout.block tree <* eof)
        (T.pack (treeDocument <> "root\n  branch\n    leaf1\n   leaf2\n")),
      reporting "recovery" statements (T.pack statementsDocument)
    ]

-- | Run a parser and then consume the white space after it.
lexeme :: Parser a -> Parser a
lexeme = L.lexeme space

-- | Match a chunk and then consume the white space after it.
symbol :: Text -> Parser Text
symbol = L.symbol space

-- | Measure a parser that fails, including the rendering of its errors.
reporting :: String -> Parser a -> Text -> Bench
reporting name p = bench name . nf run
  where
    run s =
      case parse p "" s of
        Left bundle -> errorBundlePretty bundle
        Right _ -> error (name <> ": the parser succeeds")

----------------------------------------------------------------------------
-- JSON

-- | A JSON value.
data Json
  = JNull
  | JBool Bool
  | JNumber Scientific
  | JString Text
  | JArray [Json]
  | JObject [(Text, Json)]

instance NFData Json where
  rnf = \case
    JNull -> ()
    JBool x -> rnf x
    JNumber x -> rnf x
    JString x -> rnf x
    JArray xs -> rnf xs
    JObject xs -> rnf xs

-- | A JSON document.
json :: Parser Json
json = space *> value <* eof
  where
    value =
      choice
        [ JObject <$> braces (pair `sepBy` comma),
          JArray <$> brackets (value `sepBy` comma),
          JString <$> lexeme stringLiteral,
          JNumber <$> lexeme (L.signed (pure ()) L.scientific),
          JBool True <$ symbol "true",
          JBool False <$ symbol "false",
          JNull <$ symbol "null"
        ]
        <?> "value"
    pair = (,) <$> lexeme stringLiteral <* symbol ":" <*> value
    stringLiteral = char '"' *> (T.concat <$> many fragment) <* char '"'
    fragment =
      takeWhile1P (Just "character") (\x -> x /= '"' && x /= '\\')
        <|> (char '\\' *> (T.singleton <$> escape))
    escape =
      choice
        [ char '"',
          char '\\',
          char '/',
          '\b' <$ char 'b',
          '\f' <$ char 'f',
          '\n' <$ char 'n',
          '\r' <$ char 'r',
          '\t' <$ char 't',
          char 'u' *> (chr . hex <$> count 4 hexDigitChar)
        ]
    hex = Data.List.foldl' (\a d -> a * 16 + digitToInt d) 0
    braces = between (symbol "{") (symbol "}")
    brackets = between (symbol "[") (symbol "]")
    comma = symbol ","

-- | A JSON array of the given number of objects.
jsonDocument :: Int -> String
jsonDocument n = "[\n" <> intercalate ",\n" (object <$> [1 .. n]) <> "\n]\n"
  where
    object i =
      concat
        [ "  {\"id\": ",
          show i,
          ", \"name\": \"item ",
          show i,
          "\", \"price\": ",
          show (fromIntegral i * 1.25 :: Double),
          ", \"delta\": -",
          show (i `rem` 17),
          "e-3, \"tags\": [\"alpha\", \"beta\", \"",
          show (i `rem` 7),
          "\"], \"active\": ",
          if even i then "true" else "false",
          ", \"parent\": null, \"note\": ",
          "\"a \\\"quoted\\\" word, a \\\\ backslash, and \\u00e9\\n\"}"
        ]

-- | Like 'jsonDocument', but the last object lacks a colon.
brokenJsonDocument :: String
brokenJsonDocument =
  take (length document' - 3) document'
    <> ",\n  {\"id\": 201, \"name\" \"item 201\"}\n]\n"
  where
    document' = jsonDocument 200

----------------------------------------------------------------------------
-- CSV

-- | A CSV document.
csv :: ByteParser [[B.ByteString]]
csv = sepEndBy1 record B.eol
  where
    record = notFollowedBy eof *> sepBy1 field (B.char 44)
    field = label "field" (escaped <|> unescaped)
    escaped =
      B.pack
        <$> between
          (B.char 34)
          (B.char 34)
          (many (anySingleBut 34 <|> (34 <$ B.string "\"\"")))
    unescaped =
      takeWhileP
        (Just "unescaped character")
        (\x -> x /= 44 && x /= 34 && x /= 10 && x /= 13)

-- | Rows of comma-separated fields, some of them quoted.
csvDocument :: String
csvDocument = concatMap row [1 .. 1000 :: Int]
  where
    row i =
      intercalate
        ","
        [ if i `rem` 5 == 0 then "\"foo\"\" bar\"" else "something",
          show i,
          if even i then "yes" else "",
          "\"here we go\"",
          "\"Meet me in Montauk, at the end.\""
        ]
        <> if i `rem` 3 == 0 then "\r\n" else "\n"

----------------------------------------------------------------------------
-- Log

-- | An entry of a log: time, address, and product.
type LogEntry =
  ((Int, Int, Int, Int, Int, Int), (Word8, Word8, Word8, Word8), Int)

-- | Lines of a log.
logEntries :: ByteParser [LogEntry]
logEntries = many (entry <* B.eol)
  where
    entry = (,,) <$> time <* B.char 32 <*> address <* B.char 32 <*> product'
    time =
      (,,,,,)
        <$> digits 4
        <* B.char 45
        <*> digits 2
        <* B.char 45
        <*> digits 2
        <* B.char 32
        <*> digits 2
        <* B.char 58
        <*> digits 2
        <* B.char 58
        <*> digits 2
    digits n =
      Data.List.foldl' (\a d -> a * 10 + fromIntegral (d - 48)) 0
        <$> count n B.digitChar
    address =
      (,,,)
        <$> BL.decimal
        <* B.char 46
        <*> BL.decimal
        <* B.char 46
        <*> BL.decimal
        <* B.char 46
        <*> BL.decimal
    product' =
      choice
        [ 0 <$ B.string "mouse",
          1 <$ B.string "keyboard",
          2 <$ B.string "monitor",
          3 <$ B.string "speakers"
        ]

-- | Lines of a log of purchases.
logDocument :: String
logDocument = concatMap line [0 .. 999 :: Int]
  where
    line i =
      concat
        [ "2013-06-",
          pad (1 + i `rem` 28),
          " ",
          pad (i `rem` 24),
          ":",
          pad (i `rem` 60),
          ":",
          pad (i * 7 `rem` 60),
          " ",
          intercalate "." [show (i * k `rem` 256) | k <- [1, 3, 7, 11]],
          " ",
          ["mouse", "keyboard", "monitor", "speakers"] !! (i `rem` 4),
          "\n"
        ]
    pad x = if x < 10 then '0' : show x else show x

----------------------------------------------------------------------------
-- Expressions

-- | An arithmetic expression.
data Expr
  = Var Text
  | Num Integer
  | Neg Expr
  | Bin Char Expr Expr

instance NFData Expr where
  rnf = \case
    Var x -> rnf x
    Num x -> rnf x
    Neg x -> rnf x
    Bin o x y -> rnf o `seq` rnf x `seq` rnf y

-- | An expression terminated by a semicolon.
expression :: Parser Expr
expression = space *> expr <* symbol ";"
  where
    expr = makeExprParser term table <?> "expression"
    term =
      choice
        [ between (symbol "(") (symbol ")") expr,
          Var <$> lexeme (takeWhile1P (Just "letter") isLetter),
          Num <$> lexeme L.decimal
        ]
        <?> "term"
    table =
      [ [Prefix (Neg <$ symbol "-")],
        [InfixR (Bin '^' <$ symbol "^")],
        [InfixL (Bin '*' <$ symbol "*"), InfixL (Bin '/' <$ symbol "/")],
        [InfixL (Bin '+' <$ symbol "+"), InfixL (Bin '-' <$ symbol "-")]
      ]

-- | Lines of arithmetic expressions.
expressionsDocument :: String
expressionsDocument = concatMap line [0 .. 299 :: Int]
  where
    line i =
      concat
        [ "(alpha + ",
          show i,
          ") * beta - -gamma / (delta ^ 2 ^ ",
          show (i `rem` 5),
          ") + epsilon * (zeta - 7);\n"
        ]

----------------------------------------------------------------------------
-- Indentation

-- | A tree of names.
data Tree = Node Text [Tree]

instance NFData Tree where
  rnf (Node x xs) = rnf x `seq` rnf xs

-- | A tree whose children are indented under their parent.
tree :: Parser Tree
tree =
  Layout.item (Node <$> name <*> option [] (NE.toList <$> Layout.block tree))
  where
    name =
      L.lexeme scn (Layout.onside (takeWhile1P (Just "name") isAlphaNum))
    scn = L.space space1 (L.skipLineComment "#") empty

-- | Trees three levels deep, with comments.
treeDocument :: String
treeDocument = concatMap root [0 .. 99 :: Int]
  where
    root i =
      concat
        [ "root" <> show i <> "\n",
          "  # the first branch\n",
          "  branch\n",
          "    leaf1\n",
          "    leaf2\n",
          "  branch\n",
          "    leaf1\n",
          "      deep1\n",
          "      deep2\n",
          "    leaf2\n"
        ]

----------------------------------------------------------------------------
-- Recovery

-- | Statements, where the parser recovers from errors in them.
statements :: Parser [Maybe (Text, Integer)]
statements = space *> many statement <* eof
  where
    statement = withRecovery recover (Just <$> assignment)
    assignment =
      (,)
        <$> (symbol "let" *> lexeme (takeWhile1P (Just "letter") isLetter))
        <*> (symbol "=" *> lexeme L.decimal)
        <* symbol ";"
    recover e =
      Nothing
        <$ registerParseError e
        <* takeWhileP Nothing (/= ';')
        <* symbol ";"

-- | Statements, every seventh of which is malformed.
statementsDocument :: String
statementsDocument = concatMap line [0 .. 699 :: Int]
  where
    line i
      | i `rem` 7 == 3 = "let = " <> show i <> ";\n"
      | i `rem` 7 == 6 = "let x" <> show i <> " " <> show i <> ";\n"
      | otherwise = "let x = " <> show i <> ";\n"
