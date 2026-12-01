{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector3
( Vector3 (..)
, cross
) where

import Rinne.Prelude

data Vector3 = Vector3 !Float !Float !Float
  deriving (Show, Eq, Ord)

{-# INLINE cross #-}
infix 8 `cross`
cross :: Vector3 -> Vector3 -> Vector3
Vector3 x1 y1 z1 `cross` Vector3 x2 y2 z2 = Vector3 x y z
  where x = y1 * z2 - y2 * z1
        y = z1 * x2 - z2 * x1
        z = x1 * y2 - x2 * y1

instance {-# OVERLAPPING #-} Semigroup (Sum Vector3) where
  Sum a <> Sum b = Sum (Vector3 (x1 + x2) (y1 + y2) (z1 + z2))
    where Vector3 x1 y1 z1 = a
          Vector3 x2 y2 z2 = b

instance {-# OVERLAPPING #-} Monoid (Sum Vector3) where
  mempty = Sum (Vector3 0 0 0)

instance Group (Sum Vector3) where
  inverse (Sum (Vector3 x y z)) = Sum (Vector3 (-x) (-y) (-z))

instance Abelian (Sum Vector3) where

type instance Scalar Vector3 = Float

instance Module Vector3 where
  {-# INLINE (.*) #-}
  s .* Vector3 x y z = Vector3 (s * x) (s * y) (s * z)

instance InnerProduct Vector3 where
  {-# INLINE dot #-}
  a `dot` b = x1 * x2 + y1 * y2 + z1 * z2
    where Vector3 x1 y1 z1 = a
          Vector3 x2 y2 z2 = b
