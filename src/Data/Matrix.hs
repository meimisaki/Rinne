{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE RebindableSyntax #-}

module Data.Matrix
( Matrix (..)
, MatrixF
, pattern Matrix
, diagonal
, transpose
, adjugate
, determinant
) where

import Rinne.Prelude

import Data.Vector3
import Data.Vector4
import Data.Quaternion

newtype Matrix a = MkMatrix { getMatrix :: Vector4 (Vector4 a) }
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

type MatrixF = Matrix Float

pattern Matrix v1 v2 v3 v4 = MkMatrix (Vector4 v1 v2 v3 v4)

diagonal :: Matrix a -> Vector4 a
diagonal (Matrix v1 v2 v3 v4) = Vector4 m11 m22 m33 m44
  where Vector4 m11 _ _ _ = v1
        Vector4 _ m22 _ _ = v2
        Vector4 _ _ m33 _ = v3
        Vector4 _ _ _ m44 = v4

transpose :: Matrix a -> Matrix a
transpose (Matrix v1 v2 v3 v4) = Matrix u1 u2 u3 u4
  where Vector4 m11 m12 m13 m14 = v1
        Vector4 m21 m22 m23 m24 = v2
        Vector4 m31 m32 m33 m34 = v3
        Vector4 m41 m42 m43 m44 = v4
        u1 = Vector4 m11 m21 m31 m41
        u2 = Vector4 m12 m22 m32 m42
        u3 = Vector4 m13 m23 m33 m43
        u4 = Vector4 m14 m24 m34 m44

-- return transpose of the cofactor matrix and determinant
adjugate :: Ring a => Matrix a -> (Matrix a, a)
adjugate (Matrix v1 v2 v3 v4) = (Matrix u1 u2 u3 u4, det)
  where Vector4 m11 m12 m13 m14 = v1
        Vector4 m21 m22 m23 m24 = v2
        Vector4 m31 m32 m33 m34 = v3
        Vector4 m41 m42 m43 m44 = v4
        a0 = m11 * m22 - m21 * m12
        a1 = m11 * m32 - m31 * m12
        a2 = m11 * m42 - m41 * m12
        a3 = m21 * m32 - m31 * m22
        a4 = m21 * m42 - m41 * m22
        a5 = m31 * m42 - m41 * m32
        b0 = m13 * m24 - m23 * m14
        b1 = m13 * m34 - m33 * m14
        b2 = m13 * m44 - m43 * m14
        b3 = m23 * m34 - m33 * m24
        b4 = m23 * m44 - m43 * m24
        b5 = m33 * m44 - m43 * m34
        det = a0 * b5 - a1 * b4 + a2 * b3 + a3 * b2 - a4 * b1 + a5 * b0
        r11 = m22 * b5 - m32 * b4 + m42 * b3
        r21 = -m21 * b5 + m31 * b4 - m41 * b3
        r31 = m24 * a5 - m34 * a4 + m44 * a3
        r41 = -m23 * a5 + m33 * a4 - m43 * a3
        r12 = -m12 * b5 + m32 * b2 - m42 * b1
        r22 = m11 * b5 - m31 * b2 + m41 * b1
        r32 = -m14 * a5 + m34 * a2 - m44 * a1
        r42 = m13 * a5 - m33 * a2 + m43 * a1
        r13 = m12 * b4 - m22 * b2 + m42 * b0
        r23 = -m11 * b4 + m21 * b2 - m41 * b0
        r33 = m14 * a4 - m24 * a2 + m44 * a0
        r43 = -m13 * a4 + m23 * a2 - m43 * a0
        r14 = -m12 * b3 + m22 * b1 - m32 * b0
        r24 = m11 * b3 - m21 * b1 + m31 * b0
        r34 = -m14 * a3 + m24 * a1 - m34 * a0
        r44 = m13 * a3 - m23 * a1 + m33 * a0
        u1 = Vector4 r11 r12 r13 r14
        u2 = Vector4 r21 r22 r23 r24
        u3 = Vector4 r31 r32 r33 r34
        u4 = Vector4 r41 r42 r43 r44

determinant :: Ring a => Matrix a -> a
determinant = snd . adjugate

instance Applicative Matrix where
  pure = MkMatrix . pure . pure
  MkMatrix f <*> MkMatrix x = MkMatrix (liftA2 (<*>) f x)

instance {-# OVERLAPPING #-} Semigroup (Sum a) => Semigroup (Sum (Matrix a)) where
  (<>) = (+) `on` getMatrix . getSum

instance {-# OVERLAPPING #-} Monoid (Sum a) => Monoid (Sum (Matrix a)) where
  mempty = Sum (MkMatrix zero)

instance Group (Sum a) => Group (Sum (Matrix a)) where
  inverse = negate `over` getMatrix . getSum

instance Abelian (Sum a) => Abelian (Sum (Matrix a)) where

instance {-# OVERLAPPING #-} Field a => Semigroup (Product (Matrix a)) where
  x <> y = Product $ MkMatrix $ (<$> b) <$> (dot <$> a)
    where Product (MkMatrix a) = x
          Product (transpose -> MkMatrix b) = y

instance {-# OVERLAPPING #-} Field a => Monoid (Product (Matrix a)) where
  mempty = Product (Matrix v1 v2 v3 v4)
    where v1 = Vector4 one zero zero zero
          v2 = Vector4 zero one zero zero
          v3 = Vector4 zero zero one zero
          v4 = Vector4 zero zero zero one

instance Field a => Group (Product (Matrix a)) where
  inverse = uncurry (/.) . adjugate `over` getProduct

type instance Scalar (Matrix a) = a

instance Field a => Module (Matrix a) where
  s .* m = (s *) <$> m
