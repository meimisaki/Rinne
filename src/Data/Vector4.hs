{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector4
( Vector4 (..)
, Vector4F
, snoc
, mkVector
, mkPoint
, homoDiv
) where

import Rinne.Prelude

import Data.Vector3

data Vector4 a = Vector4 !a !a !a !a
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

type Vector4F = Vector4 Float

{-# INLINE snoc #-}
snoc :: Vector3 a -> a -> Vector4 a
snoc (Vector3 x y z) w = Vector4 x y z w

{-# INLINE mkVector #-}
mkVector :: Field a => Vector3 a -> Vector4 a
mkVector (Vector3 x y z) = Vector4 x y z zero

{-# INLINE mkPoint #-}
mkPoint :: Field a => Vector3 a -> Vector4 a
mkPoint (Vector3 x y z) = Vector4 x y z one

{-# INLINE homoDiv #-}
homoDiv :: (VectorSpace (Vector3 a), Eq a) => Vector4 a -> Vector3 a
homoDiv (Vector4 x y z w)
  | w == zero = Vector3 x y z
  | otherwise = Vector3 x y z /. w

instance Applicative Vector4 where
  pure x = Vector4 x x x x
  Vector4 f g h k <*> Vector4 x y z w = Vector4 (f x) (g y) (h z) (k w)

instance {-# OVERLAPPING #-} Semigroup (Sum a) => Semigroup (Sum (Vector4 a)) where
  (<>) = liftA2 (+) `on` getSum

instance {-# OVERLAPPING #-} Monoid (Sum a) => Monoid (Sum (Vector4 a)) where
  mempty = Sum (pure zero)

instance Group (Sum a) => Group (Sum (Vector4 a)) where
  inverse = liftA negate `over` getSum

instance Abelian (Sum a) => Abelian (Sum (Vector4 a)) where

type instance Scalar (Vector4 a) = a

instance Ring a => Module (Vector4 a) where
  {-# INLINE (.*) #-}
  s .* v = (s *) <$> v

instance Field a => InnerProduct (Vector4 a) where
  {-# INLINE dot #-}
  a `dot` b = sum (liftA2 (*) a b)
