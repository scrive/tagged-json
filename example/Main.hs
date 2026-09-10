module Main (main) where

import DerivingVia (derivingVia)
import GenericInstances (genericInstances)
import Templating (templating)

main :: IO ()
main = do
  derivingVia
  genericInstances
  templating
