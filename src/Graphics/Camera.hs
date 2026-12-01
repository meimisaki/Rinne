{-# LANGUAGE NoImplicitPrelude #-}

module Graphics.Camera
( Camera (..)
, mkLookAt
, mkOrthographic
, mkPerspective
) where

import Rinne.Prelude

import Data.Vector3
import Data.Vector4
import Data.Matrix

data Camera = Camera
  { eye :: Vector3F
  , target :: Vector3F
  , up :: Vector3F
  , field :: Float }
  deriving (Show)

mkLookAt :: Vector3F -> Vector3F -> Vector3F -> MatrixF
mkLookAt eye target up = Matrix v1 v2 v3 v4
  where xaxis = normalize up `cross` zaxis
        yaxis = zaxis `cross` xaxis
        zaxis = normalize (eye - target)
        tx = -dot xaxis eye
        ty = -dot yaxis eye
        tz = -dot zaxis eye
        v1 = snoc xaxis tx
        v2 = snoc yaxis ty
        v3 = snoc zaxis tz
        v4 = Vector4 zero zero zero one

mkOrthographic :: Float -> Float -> Float -> Float -> MatrixF
mkOrthographic width height near far = Matrix v1 v2 v3 v4
  where sx = 2 / width
        sy = 2 / height
        sz = 2 / (near - far)
        tz = (near + far) / (near - far)
        v1 = Vector4 sx zero zero zero
        v2 = Vector4 zero sy zero zero
        v3 = Vector4 zero zero sz tz
        v4 = Vector4 zero zero zero one

mkPerspective :: Float -> Float -> Float -> Float -> MatrixF
mkPerspective fov aspect near far = Matrix v1 v2 v3 v4
  where factor = recip (tan (fov / 2))
        sx = factor / aspect
        sy = factor
        sz = (near + far) / (near - far)
        tz = 2 * near * far / (near - far)
        v1 = Vector4 sx zero zero zero
        v2 = Vector4 zero sy zero zero
        v3 = Vector4 zero zero sz tz
        v4 = Vector4 zero zero (-one) zero
