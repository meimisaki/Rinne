{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Quaternion
( Quaternion (..)
, QuaternionF
, conjugate
, fromEuler, toEuler
, fromAxisAngle, toAxisAngle
) where

import Rinne.Prelude

import Data.Vector3

data Quaternion a = Quaternion !a !a !a !a
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

type QuaternionF = Quaternion Float

{-# INLINE conjugate #-}
conjugate :: Field a => Quaternion a -> Quaternion a
conjugate (Quaternion x y z w) = Quaternion (negate x) (negate y) (negate z) w

fromEuler :: (Floating a, Field a) => a -> a -> a -> Quaternion a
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

toEuler :: (RealFloat a, Field a) => Quaternion a -> (a, a, a)
toEuler (Quaternion x y z w) = (yaw, pitch, roll)
  where yaw = asin (2 * (w * y - z * x))
        pitch = atan2 (2 * (w * x + y * z)) (1 - 2 * (x * x + y * y))
        roll = atan2 (2 * (w * z + x * y)) (1 - 2 * (y * y + z * z))

fromAxisAngle :: (Floating a, Normed (Vector3 a)) => Vector3 a -> a -> Quaternion a
fromAxisAngle axis theta = Quaternion x y z w
  where Vector3 x y z = normalize axis *. sin h
        w = cos h
        h = theta * 0.5

toAxisAngle :: (Floating a, Field a) => Quaternion a -> (Vector3 a, a)
toAxisAngle (normalize -> Quaternion x y z w) = (axis, theta)
  where axis = normalize (Vector3 x y z)
        theta = 2 * acos w

instance Applicative Quaternion where
  pure x = Quaternion x x x x
  Quaternion f g h k <*> Quaternion x y z w = Quaternion (f x) (g y) (h z) (k w)

instance {-# OVERLAPPING #-} Semigroup (Sum a) => Semigroup (Sum (Quaternion a)) where
  (<>) = liftA2 (+) `on` getSum

instance {-# OVERLAPPING #-} Monoid (Sum a) => Monoid (Sum (Quaternion a)) where
  mempty = Sum (pure zero)

instance Group (Sum a) => Group (Sum (Quaternion a)) where
  inverse = liftA negate `over` getSum

instance Abelian (Sum a) => Abelian (Sum (Quaternion a)) where

instance {-# OVERLAPPING #-} Field a => Semigroup (Product (Quaternion a)) where
  Product a <> Product b = Product (Quaternion x y z w)
    where Quaternion x1 y1 z1 w1 = a
          Quaternion x2 y2 z2 w2 = b
          x = w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2
          y = w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2
          z = w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2
          w = w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2

instance {-# OVERLAPPING #-} Field a => Monoid (Product (Quaternion a)) where
  mempty = Product (Quaternion zero zero zero one)

instance (Normed (Quaternion a)) => Group (Product (Quaternion a)) where
  inverse = normalize . conjugate `over` getProduct

type instance Scalar (Quaternion a) = a

instance Ring a => Module (Quaternion a) where
  {-# INLINE (.*) #-}
  s .* v = (s *) <$> v

instance Field a => InnerProduct (Quaternion a) where
  {-# INLINE dot #-}
  a `dot` b = sum (liftA2 (*) a b)
