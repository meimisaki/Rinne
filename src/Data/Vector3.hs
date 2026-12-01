{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector3
( Vector3 (..)
, Vector3F
, cross
) where

import Rinne.Prelude

data Vector3 a = Vector3 !a !a !a
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

type Vector3F = Vector3 Float

{-# INLINE cross #-}
infix 8 `cross`
cross :: Field a => Vector3 a -> Vector3 a -> Vector3 a
Vector3 x1 y1 z1 `cross` Vector3 x2 y2 z2 = Vector3 x y z
  where x = y1 * z2 - y2 * z1
        y = z1 * x2 - z2 * x1
        z = x1 * y2 - x2 * y1

instance Applicative Vector3 where
  pure x = Vector3 x x x
  Vector3 f g h <*> Vector3 x y z = Vector3 (f x) (g y) (h z)

instance {-# OVERLAPPING #-} Semigroup (Sum a) => Semigroup (Sum (Vector3 a)) where
  (<>) = liftA2 (+) `on` getSum

instance {-# OVERLAPPING #-} Monoid (Sum a) => Monoid (Sum (Vector3 a)) where
  mempty = Sum (pure zero)

instance Group (Sum a) => Group (Sum (Vector3 a)) where
  inverse = liftA negate `over` getSum

instance Abelian (Sum a) => Abelian (Sum (Vector3 a)) where

type instance Scalar (Vector3 a) = a

instance Ring a => Module (Vector3 a) where
  {-# INLINE (.*) #-}
  s .* v = (s *) <$> v

instance Field a => InnerProduct (Vector3 a) where
  {-# INLINE dot #-}
  a `dot` b = sum (liftA2 (*) a b)
