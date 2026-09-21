{- | Compare the two derivation strategies on the same types.

"BenchDerivingVia" and "BenchTemplateHaskell" declare identical types and read
the same `BenchOptions.benchOptions`, so the only difference is the strategy.
`main` makes sure that both produce identical output before it measures
anything.

The benchmarks leave out schema derivation. `toSchema` takes a `Proxy`, so the
result is a constant that GHC computes once. A repeated measurement of it means
nothing. Schema derivation also runs once at startup in a real program.
-}
module Main (main) where

import BenchDerivingVia qualified as Via
import BenchTemplateHaskell qualified as TH
import Control.Monad (unless)
import Data.ByteString.Lazy qualified as BL
import System.Exit (die)
import Test.Tasty.Bench

main :: IO ()
main = do
  checkSameOutput
  defaultMain
    [ bgroup
        "encode"
        [ bench "DerivingVia" $ whnf (BL.length . Via.encodeRoot) 1
        , comparedWith "encode" . bench "TemplateHaskell" $ whnf (BL.length . TH.encodeRoot) 1
        ]
    , bgroup
        "decode"
        [ bench "DerivingVia" $ whnf Via.decodeRoot viaBytes
        , comparedWith "decode" . bench "TemplateHaskell" $ whnf TH.decodeRoot thBytes
        ]
    ]
 where
  viaBytes = Via.encodeRoot 1
  thBytes = TH.encodeRoot 1

{- | Report a benchmark as a ratio against the @DerivingVia@ benchmark in the
same group.
-}
comparedWith :: String -> Benchmark -> Benchmark
comparedWith group =
  bcompare ("$NF == \"DerivingVia\" && $(NF-1) == \"" <> group <> "\"")

{- | A benchmark only means something when both strategies do the same work.
If they disagree, stop before measuring.
-}
checkSameOutput :: IO ()
checkSameOutput = do
  unless (Via.encodeRoot 1 == TH.encodeRoot 1) . die $
    "the two strategies encode differently:\n  via: "
      <> show (Via.encodeRoot 1)
      <> "\n  th:  "
      <> show (TH.encodeRoot 1)
  unless (Via.rootSchema == TH.rootSchema) $
    die "the two strategies produce different schemas"
  unless (Via.decodeRoot (TH.encodeRoot 1) && TH.decodeRoot (Via.encodeRoot 1)) $
    die "the two strategies cannot read each other's output"
