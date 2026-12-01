{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Rinne.Prelude
( module Prelude
, module Control.Category
, module Control.Applicative
, module Control.Monad
, module Data.Monoid
, module Data.Functor
, module Data.Foldable
, module Data.Traversable
, over, on
, Group (..)
, Abelian (..)
, (+), (-), (*), (/)
, zero, one
, negate, recip
, sum, product
, Scalar, Ring, Field
, Module (..)
, VectorSpace (..)
, InnerProduct (..)
, Normed (..)
, MetricSpace (..)
, cosine, angle
, mix, clamp
) where

import Prelude hiding
  ( id, (.)
  , (+), (-), (*), (/)
  , negate, recip
  , sum, product )
import qualified Prelude as P

import Control.Category
import Control.Applicative
import Control.Monad
import Data.Coerce
import Data.Monoid
import Data.Functor
import Data.Foldable hiding (sum, product)
import Data.Traversable

{-# INLINE over #-}
infixl 1 `over`
over :: Coercible a b => (a -> a) -> (b -> a) -> (b -> b)
f `over` g = coerce f

{-# INLINE on #-}
infixl 1 `on`
on :: Coercible a b => (a -> a -> a) -> (b -> a) -> (b -> b -> b)
f `on` g = coerce f

class Monoid a => Group a where
  inverse :: a -> a

class Group a => Abelian a where

infixl 6 +, -
infixl 7 *, /

{-# INLINE (+) #-}
(+) :: Semigroup (Sum a) => a -> a -> a
(+) = (<>) `on` Sum

{-# INLINE (-) #-}
(-) :: Group (Sum a) => a -> a -> a
a - b = a + negate b

{-# INLINE (*) #-}
(*) :: Semigroup (Product a) => a -> a -> a
(*) = (<>) `on` Product

{-# INLINE (/) #-}
(/) :: Group (Product a) => a -> a -> a
a / b = a * recip b

{-# INLINE zero #-}
zero :: Monoid (Sum a) => a
zero = getSum mempty

{-# INLINE one #-}
one :: Monoid (Product a) => a
one = getProduct mempty

{-# INLINE negate #-}
negate :: Group (Sum a) => a -> a
negate = inverse `over` Sum

{-# INLINE recip #-}
recip :: Group (Product a) => a -> a
recip = inverse `over` Product

sum :: (Foldable t, Monoid (Sum a)) => t a -> a
sum = coerce . foldMap Sum

product :: (Foldable t, Monoid (Product a)) => t a -> a
product = coerce . foldMap Product

instance {-# OVERLAPPABLE #-} P.Num a => Group (Sum a) where
  inverse = P.negate `over` getSum

instance {-# OVERLAPPABLE #-} P.Num a => Abelian (Sum a) where

instance {-# OVERLAPPABLE #-} P.Fractional a => Group (Product a) where
  inverse = P.recip `over` getProduct

instance {-# OVERLAPPABLE #-} P.Fractional a => Abelian (Product a) where

type family Scalar a :: *

type Ring a = (Abelian (Sum a), Monoid (Product a))

type Field a = (Ring a, Abelian (Product a))

class (Ring (Scalar m), Abelian (Sum m)) => Module m where
  {-# INLINE (.*) #-}
  {-# INLINE (*.) #-}
  infixl 7 .*
  infixr 7 *.
  (.*) :: Scalar m -> m -> m
  (*.) :: m -> Scalar m -> m
  {-# MINIMAL (.*) | (*.) #-}
  (.*) = flip (*.)
  (*.) = flip (.*)

class (Module m, Field (Scalar m)) => VectorSpace m where
  {-# INLINE (/.) #-}
  infixr 7 /.
  (/.) :: m -> Scalar m -> m
  m /. s = m *. recip s

instance {-# OVERLAPPABLE #-} (Module m, Field (Scalar m)) => VectorSpace m where

class VectorSpace a => InnerProduct a where
  infix 7 `dot`
  dot :: a -> a -> Scalar a

class VectorSpace a => Normed a where
  {-# INLINE normalize #-}
  magnitude :: a -> Scalar a
  normalize :: a -> a
  {-# MINIMAL magnitude #-}
  normalize v = v /. magnitude v

instance {-# OVERLAPPABLE #-} (Floating (Scalar a), InnerProduct a) => Normed a where
  {-# INLINE magnitude #-}
  magnitude a = sqrt (a `dot` a)

class MetricSpace a where
  distance :: a -> a -> Scalar a

instance {-# OVERLAPPABLE #-} Normed a => MetricSpace a where
  {-# INLINE distance #-}
  distance a b = magnitude (a - b)

{-# INLINE cosine #-}
cosine :: (InnerProduct a, Normed a) => a -> a -> Scalar a
cosine a b = dot a b / (magnitude a * magnitude b)

{-# INLINE angle #-}
angle :: (Floating (Scalar a), InnerProduct a, Normed a) => a -> a -> Scalar a
angle a b = acos (cosine a b)

{-# INLINE mix #-}
mix :: Module a => a -> a -> Scalar a -> a
mix x y a = x *. (one - a) + y *. a

{-# INLINE clamp #-}
clamp :: Ord a => a -> a -> a -> a
clamp a b = max a . min b
