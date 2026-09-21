module Main (main) where

import DerivingVia (derivingVia)
import GenericInstances (genericInstances)
import TemplateHaskell (templateHaskell)

main :: IO ()
main = do
  derivingVia
  genericInstances
  templateHaskell
