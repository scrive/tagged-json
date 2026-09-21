{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The same types as "BenchDerivingVia", derived with Template Haskell.
module BenchTemplateHaskell (
  Root,
  mkRoot,
  encodeRoot,
  decodeRoot,
  rootSchema,
) where

import BenchOptions (benchOptions)
import Data.Aeson (Value, decode, encode, toJSON)
import Data.ByteString.Lazy qualified as BL
import Data.OpenApi (toSchema)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Deriving.TaggedJson.TH

data Leaf = MkLeaf
  { leafName :: Text
  , leafCount :: Int
  , leafRatio :: Double
  , leafActive :: Bool
  , leafNote :: Maybe Text
  , leafLimit :: Maybe Int
  }
  deriving stock (Eq, Show)

instance SchemaDetails Leaf

$(deriveUntagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] (benchOptions "leaf") ''Leaf)

data Shape
  = ShapeCircle Leaf
  | ShapeSquare Leaf
  | ShapeTriangle Leaf
  deriving stock (Eq, Show)

instance SchemaDetails Shape

$(deriveTagged [DeriveToKeyMap, DeriveToJSON, DeriveFromJSON, DeriveToSchema] "kind" (benchOptions "Shape") ''Shape)

data Root = MkRoot
  { rootFirst :: Shape
  , rootSecond :: Shape
  , rootThird :: Shape
  }
  deriving stock (Eq, Show)

instance SchemaDetails Root

$(deriveUntagged [DeriveToJSON, DeriveFromJSON, DeriveToSchema] (benchOptions "root") ''Root)

mkRoot :: Int -> Root
mkRoot n =
  MkRoot
    { rootFirst = ShapeCircle (leaf n)
    , rootSecond = ShapeSquare (leaf (n + 1))
    , rootThird = ShapeTriangle (leaf (n + 2))
    }
 where
  leaf k = MkLeaf "a name" k 1.5 True (Just "a note") (Just k)
{-# NOINLINE mkRoot #-}

encodeRoot :: Int -> BL.ByteString
encodeRoot = encode . mkRoot
{-# NOINLINE encodeRoot #-}

decodeRoot :: BL.ByteString -> Bool
decodeRoot bytes = case decode bytes of
  Just root -> (root :: Root) `seq` True
  Nothing -> False
{-# NOINLINE decodeRoot #-}

rootSchema :: Value
rootSchema = toJSON (toSchema (Proxy :: Proxy Root))
