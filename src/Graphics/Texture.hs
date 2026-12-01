{-# LANGUAGE NoImplicitPrelude #-}

module Graphics.Texture
( Texture (..)
) where

import Rinne.Prelude

class Texture a where
  type Texel a :: *
  type TexCoord a :: *
  fetch :: a -> TexCoord a -> Texel a

newtype Texture2D a = Texture2D { getTexture2D :: Array Vector2I a }
  deriving (Show, Functor, Foldable, Traversable)

data Orientation
  = CubeRight
  | CubeLeft
  | CubeTop
  | CubeBottom
  | CubeFront
  | CubeBack
  deriving (Show, Eq, Ord, Enum)

data TextureCube a = TextureCube
  { right :: Texture2D a
  , left :: Texture2D a
  , top :: Texture2D a
  , bottom :: Texture2D a
  , front :: Texture2D a
  , back :: Texture2D a }
