module Bench.Position (benchmarks) where

import Data.Text qualified as T
import Lynceus

import Bench.Utils
import Text.Megaparsec
import Text.Megaparsec.State (initialPosState)

-- | The instances of 'TraversableStream' for the built-in character and
-- byte streams, measured on reaching offsets in a document at once and in
-- steps of a few tokens.
benchmarks :: Group
benchmarks =
  group "position" . concat $
    [ positions "String" id,
      positions "Text" T.pack,
      positions "lazy Text" lazyText,
      positions "ByteString" utf8,
      positions "lazy ByteString" lazyBytes
    ]

-- | Measure 'reachOffset' and 'reachOffsetNoLine' on a stream.
positions ::
  TraversableStream s =>
  -- | Name of the stream
  String ->
  -- | How to make a stream
  (String -> s) ->
  [Bench]
positions name make =
  [ bench
      (name <> " reachOffset")
      (nf (summary . reachOffset end . start) s),
    bench
      (name <> " reachOffset steps")
      (nf (steps 41 reachOffset . start) s),
    bench
      (name <> " reachOffsetNoLine")
      (nf (summary . noLine . reachOffsetNoLine end . start) s),
    bench
      (name <> " reachOffsetNoLine steps")
      (nf (steps 13 (\o -> noLine . reachOffsetNoLine o) . start) s)
  ]
  where
    s = make (document 500)
    start = initialPosState ""
    end = 30000
    noLine pst = (Nothing :: Maybe String, pst)
    summary (line, pst) = (line, pstateSourcePos pst, pstateLinePrefix pst)
    steps k f = go 0 [7, 7 + k .. end]
      where
        go !acc [] pst = (acc, pstateSourcePos pst)
        go !acc (o : os) pst =
          let (line, pst') = f o pst
           in go (acc + maybe 0 length line) os pst'
{-# INLINE positions #-}
