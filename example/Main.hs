module Main (main) where

import GenericInstances (genericInstances)
import DerivingVia (derivingVia)

main :: IO ()
main = do
  derivingVia
  genericInstances
