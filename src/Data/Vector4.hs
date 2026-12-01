{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector4
( Vector4 (..)
, snoc
, mkVector
, mkPoint
, homoDiv
) where

import Rinne.Prelude

import Data.Vector3

data Vector4 = Vector4 !Float !Float !Float !Float
  deriving (Show, Eq, Ord)

{-# INLINE snoc #-}
snoc :: Vector3 -> Float -> Vector4
snoc (Vector3 x y z) w = Vector4 x y z w

{-# INLINE mkVector #-}
mkVector :: Vector3 -> Vector4
mkVector (Vector3 x y z) = Vector4 x y z 0

{-# INLINE mkPoint #-}
mkPoint :: Vector3 -> Vector4
mkPoint (Vector3 x y z) = Vector4 x y z 1

{-# INLINE homoDiv #-}
homoDiv :: Vector4 -> Vector3
homoDiv (Vector4 x y z w)
  | w == 0 = Vector3 x y z
  | otherwise = Vector3 x y z /. w

instance {-# OVERLAPPING #-} Semigroup (Sum Vector4) where
  Sum a <> Sum b = Sum (Vector4 (x1 + x2) (y1 + y2) (z1 + z2) (w1 + w2))
    where Vector4 x1 y1 z1 w1 = a
          Vector4 x2 y2 z2 w2 = b

instance {-# OVERLAPPING #-} Monoid (Sum Vector4) where
  mempty = Sum (Vector4 0 0 0 0)

instance Group (Sum Vector4) where
  inverse (Sum (Vector4 x y z w)) = Sum (Vector4 (-x) (-y) (-z) (-w))

instance Abelian (Sum Vector4) where

type instance Scalar Vector4 = Float

instance Module Vector4 where
  {-# INLINE (.*) #-}
  s .* Vector4 x y z w = Vector4 (s * x) (s * y) (s * z) (s * w)

instance InnerProduct Vector4 where
  {-# INLINE dot #-}
  a `dot` b = x1 * x2 + y1 * y2 + z1 * z2 + w1 * w2
    where Vector4 x1 y1 z1 w1 = a
          Vector4 x2 y2 z2 w2 = b
