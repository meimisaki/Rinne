{-# OPTIONS_GHC -fplugin GHC.TypeLits.Normalise #-}

{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Matrix
( Matrix (..)
, matrix
, determinant
, diagonal
, eliminate
, transpose
, multiply
) where

import Rinne.Prelude

import Data.Natural
import Data.Vector

newtype Matrix n m a = Matrix { getMatrix :: Vector n (Vector m a) }
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

matrix :: (Natty n, Natty m) => [[a]] -> Matrix n m a
matrix = Matrix . vector . map vector

determinant :: Field a => Matrix n n a -> a
determinant = product . diagonal . eliminate

diagonal :: Matrix n n a -> Vector n a
diagonal (Matrix xs) = go xs
  where go :: Vector n (Vector n a) -> Vector n a
        go VNil = VNil
        go (VCon x xs) = vhead x `VCon` go (vtail <$> xs)

eliminate :: Matrix n m a -> Matrix n m a
eliminate = undefined

transpose :: Natty m => Matrix n m a -> Matrix m n a
transpose (Matrix xs) = Matrix (go xs)
  where go :: Natty m => Vector n (Vector m a) -> Vector m (Vector n a)
        go VNil = pure VNil
        go (VCon VNil _) = VNil
        go xs@(VCon (VCon _ _) _) = (vhead <$> xs) `VCon` go (vtail <$> xs)

multiply :: (Natty m, Natty k, Field a) => Matrix n m a -> Matrix m k a -> Matrix n k a
Matrix a `multiply` (transpose -> Matrix b) = Matrix ((<$> b) <$> (dot <$> a))

instance (Natty n, Natty m) => Applicative (Matrix n m) where
  pure = Matrix . pure . pure
  Matrix f <*> Matrix x = Matrix (liftA2 (<*>) f x)

instance {-# OVERLAPPING #-} (Natty n, Natty m, Semigroup (Sum a)) => Semigroup (Sum (Matrix n m a)) where
  (<>) = liftA2 (+) `on` getSum

instance {-# OVERLAPPING #-} (Natty n, Natty m, Monoid (Sum a)) => Monoid (Sum (Matrix n m a)) where
  mempty = Sum (pure zero)

instance (Natty n, Natty m, Group (Sum a)) => Group (Sum (Matrix n m a)) where
  inverse = negate `over` getMatrix . getSum

instance (Natty n, Natty m, Abelian (Sum a)) => Abelian (Sum (Matrix n m a)) where

instance {-# OVERLAPPING #-} (Natty n, Field a) => Semigroup (Product (Matrix n n a)) where
  (<>) = multiply `on` getProduct

identity :: Field a => Natural n -> Vector n (Vector n a)
identity Zero = VNil
identity (Succ n) = (one `VCon` pure zero) `VCon` (VCon zero <$> identity n)

instance {-# OVERLAPPING #-} (Natty n, Field a) => Monoid (Product (Matrix n n a)) where
  mempty = Product (Matrix (identity natty))

instance (Natty n, Field a) => Group (Product (Matrix n n a)) where
  inverse = undefined

type instance Scalar (Matrix n m a) = a

instance (Natty n, Natty m, Field a) => Module (Matrix n m a) where
  s .* a = (s *) <$> a
