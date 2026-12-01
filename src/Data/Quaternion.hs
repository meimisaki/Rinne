{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Quaternion
( Quaternion (..)
, conjugate
, fromEuler, toEuler
, fromAxisAngle, toAxisAngle
) where

import Rinne.Prelude

import Data.Vector3

data Quaternion = Quaternion !Float !Float !Float !Float
  deriving (Show, Eq, Ord)

{-# INLINE conjugate #-}
conjugate :: Quaternion -> Quaternion
conjugate (Quaternion x y z w) = Quaternion (-x) (-y) (-z) w

fromEuler :: Float -> Float -> Float -> Quaternion
fromEuler yaw pitch roll = Quaternion x y z w
  where w = cp * cy * cr + sp * sy * sr
        x = sp * cy * cr - cp * sy * sr
        y = cp * sy * cr + sp * cy * sr
        z = cp * cy * sr - sp * sy * cr
        sp = sin pitch
        sy = sin yaw
        sr = sin roll
        cp = cos pitch
        cy = cos yaw
        cr = cos roll

toEuler :: Quaternion -> (Float, Float, Float)
toEuler (Quaternion x y z w) = (yaw, pitch, roll)
  where yaw = asin (2 * (w * y - z * x))
        pitch = atan2 (2 * (w * x + y * z)) (1 - 2 * (x * x + y * y))
        roll = atan2 (2 * (w * z + x * y)) (1 - 2 * (y * y + z * z))

fromAxisAngle :: Vector3 -> Float -> Quaternion
fromAxisAngle axis theta = Quaternion x y z w
  where Vector3 x y z = normalize axis *. sin h
        w = cos h
        h = theta * 0.5

toAxisAngle :: Quaternion -> (Vector3, Float)
toAxisAngle (normalize -> Quaternion x y z w) = (axis, theta)
  where axis = normalize (Vector3 x y z)
        theta = 2 * acos w

instance {-# OVERLAPPING #-} Semigroup (Sum Quaternion) where
  Sum a <> Sum b = Sum (Quaternion (x1 + x2) (y1 + y2) (z1 + z2) (w1 + w2))
    where Quaternion x1 y1 z1 w1 = a
          Quaternion x2 y2 z2 w2 = b

instance {-# OVERLAPPING #-} Monoid (Sum Quaternion) where
  mempty = Sum (Quaternion 0 0 0 0)

instance Group (Sum Quaternion) where
  inverse (Sum (Quaternion x y z w)) = Sum (Quaternion (-x) (-y) (-z) (-w))

instance Abelian (Sum Quaternion) where

instance {-# OVERLAPPING #-} Semigroup (Product Quaternion) where
  Product a <> Product b = Product (Quaternion x y z w)
    where Quaternion x1 y1 z1 w1 = a
          Quaternion x2 y2 z2 w2 = b
          x = w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2
          y = w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2
          z = w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2
          w = w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2

instance {-# OVERLAPPING #-} Monoid (Product Quaternion) where
  mempty = Product (Quaternion 0 0 0 1)

instance Group (Product Quaternion) where
  inverse = normalize . conjugate `over` getProduct

type instance Scalar Quaternion = Float

instance Module Quaternion where
  {-# INLINE (.*) #-}
  s .* Quaternion x y z w = Quaternion (s * x) (s * y) (s * z) (s * w)

instance InnerProduct Quaternion where
  {-# INLINE dot #-}
  a `dot` b = x1 * x2 + y1 * y2 + z1 * z2 + w1 * w2
    where Quaternion x1 y1 z1 w1 = a
          Quaternion x2 y2 z2 w2 = b
