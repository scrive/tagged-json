{-# LANGUAGE OverloadedStrings #-}

-- | The benchmark types, derived with @DerivingVia@.
module BenchDerivingVia (
  Root,
  mkRoot,
  encodeRoot,
  decodeRoot,
  rootSchema,
) where

import BenchOptions (Tagged, Untagged)
import Data.Aeson (FromJSON, ToJSON, Value, decode, encode, toJSON)
import Data.ByteString.Lazy qualified as BL
import Data.OpenApi (ToSchema, toSchema)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Deriving.TaggedJson
import GHC.Generics (Generic)

data Leaf = MkLeaf
  { leafName :: Text
  , leafCount :: Int
  , leafRatio :: Double
  , leafActive :: Bool
  , leafNote :: Maybe Text
  , leafLimit :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Untagged "leaf" Leaf

instance SchemaDetails Leaf

data Shape
  = ShapeCircle Leaf
  | ShapeSquare Leaf
  | ShapeTriangle Leaf
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema, ToKeyMap) via Tagged "Shape" "kind" Shape

instance SchemaDetails Shape

data Root = MkRoot
  { rootFirst :: Shape
  , rootSecond :: Shape
  , rootThird :: Shape
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON, FromJSON, ToSchema) via Untagged "root" Root

instance SchemaDetails Root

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
