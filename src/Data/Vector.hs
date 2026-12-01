{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise #-}

{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TypeFamilies #-}

module Data.Vector
( Vector (..)
, vector
, vhead
, vtail
, vappend
, vmodify
) where

import Rinne.Prelude

import Data.Natural

data Vector :: Nat -> * -> * where
  VNil :: Vector 0 a
  VCon :: a -> Vector n a -> Vector (n + 1) a

deriving instance Show a => Show (Vector n a)
deriving instance Eq a => Eq (Vector n a)
deriving instance Ord a => Ord (Vector n a)
deriving instance Functor (Vector n)
deriving instance Foldable (Vector n)
deriving instance Traversable (Vector n)

vcopy :: Natural n -> [a] -> Vector n a
vcopy Zero _ = VNil
vcopy (Succ n) (x:xs) = x `VCon` vcopy n xs

vector :: Natty n => [a] -> Vector n a
vector = vcopy natty

vhead :: Vector (n + 1) a -> a
vhead (VCon x _) = x

vtail :: Vector (n + 1) a -> Vector n a
vtail (VCon _ xs) = xs

--vlength :: Vector n a -> Int
--vlength v = fromIntegral . natVal . asNatProxy

vappend :: Vector n a -> Vector m a -> Vector (n + m) a
vappend = undefined
--vappend VNil ys = ys
--vappend (VCon x xs) ys = VCon x (vappend xs ys)

vmodify :: (a -> a) -> Natural n -> Vector m a -> Vector m a
vmodify _ _ VNil = VNil
vmodify f Zero (VCon x xs) = f x `VCon` xs
vmodify f (Succ n) (VCon x xs) = x `VCon` vmodify f n xs

vpure :: Natural n -> a -> Vector n a
vpure Zero _ = VNil
vpure (Succ n) x = x `VCon` vpure n x

vap :: Vector n (a -> b) -> Vector n a -> Vector n b
VNil `vap` VNil = VNil
VCon f fs `vap` VCon x xs = f x `VCon` vap fs xs

instance Natty n => Applicative (Vector n) where
  pure = vpure natty
  (<*>) = vap

instance {-# OVERLAPPING #-} (Natty n, Semigroup (Sum a)) => Semigroup (Sum (Vector n a)) where
  (<>) = liftA2 (+) `on` getSum

instance {-# OVERLAPPING #-} (Natty n, Monoid (Sum a)) => Monoid (Sum (Vector n a)) where
  mempty = Sum (pure zero)

instance (Natty n, Group (Sum a)) => Group (Sum (Vector n a)) where
  inverse = liftA negate `over` getSum

instance (Natty n, Abelian (Sum a)) => Abelian (Sum (Vector n a)) where

type instance Scalar (Vector n a) = a

instance (Natty n, Ring a) => Module (Vector n a) where
  s .* v = (s *) <$> v

instance (Natty n, Field a) => InnerProduct (Vector n a) where
  a `dot` b = sum (liftA2 (*) a b)

-- debug

newtype Matrix n m a = Matrix { getMatrix :: Vector n (Vector m a) }
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

transpose :: Matrix n m a -> Matrix m n a
transpose (Matrix xs) = Matrix (go xs)
  where go :: Vector n (Vector m a) -> Vector m (Vector n a)
        go VNil = pure VNil
        go (VCon VNil _) = VNil
        go xs@(VCon (VCon _ _) _) = (vhead <$> xs) `VCon` go (vtail <$> xs)
