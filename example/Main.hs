module Main (main) where

import DerivingVia (derivingVia)
import GenericInstances (genericInstances)

main :: IO ()
main = do
  derivingVia
  genericInstances
