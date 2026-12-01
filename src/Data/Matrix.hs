{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Matrix
( Matrix (..)
, diagonal
, transpose
, adjugate
, determinant
) where

import Rinne.Prelude

import Data.Vector3
import Data.Vector4
import Data.Quaternion

data Matrix = Matrix !Vector4 !Vector4 !Vector4 !Vector4
  deriving (Show, Eq, Ord)

diagonal :: Matrix -> Vector4
diagonal (Matrix v1 v2 v3 v4) = Vector4 m11 m22 m33 m44
  where Vector4 m11 _ _ _ = v1
        Vector4 _ m22 _ _ = v2
        Vector4 _ _ m33 _ = v3
        Vector4 _ _ _ m44 = v4

transpose :: Matrix -> Matrix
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
adjugate :: Matrix -> (Matrix, Float)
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

determinant :: Matrix -> Float
determinant = snd . adjugate

instance {-# OVERLAPPING #-} Semigroup (Sum Matrix) where
  Sum a <> Sum b = Sum (Matrix (v1 + u1) (v2 + u2) (v3 + u3) (v4 + u4))
    where Matrix v1 v2 v3 v4 = a
          Matrix u1 u2 u3 u4 = b

instance {-# OVERLAPPING #-} Monoid (Sum Matrix) where
  mempty = Sum (Matrix zero zero zero zero)

instance Group (Sum Matrix) where
  inverse (Sum (Matrix v1 v2 v3 v4)) = Sum (Matrix u1 u2 u3 u4)
    where u1 = negate v1
          u2 = negate v2
          u3 = negate v3
          u4 = negate v4

instance Abelian (Sum Matrix) where

instance {-# OVERLAPPING #-} Semigroup (Product Matrix) where
  Product a <> Product (transpose -> b) = Product (Matrix r1 r2 r3 r4)
    where Matrix v1 v2 v3 v4 = a
          Matrix u1 u2 u3 u4 = b
          r1 = Vector4 (v1 `dot` u1) (v1 `dot` u2) (v1 `dot` u3) (v1 `dot` u4)
          r2 = Vector4 (v2 `dot` u1) (v2 `dot` u2) (v2 `dot` u3) (v2 `dot` u4)
          r3 = Vector4 (v3 `dot` u1) (v3 `dot` u2) (v3 `dot` u3) (v3 `dot` u4)
          r4 = Vector4 (v4 `dot` u1) (v4 `dot` u2) (v4 `dot` u3) (v4 `dot` u4)

instance {-# OVERLAPPING #-} Monoid (Product Matrix) where
  mempty = Product (Matrix v1 v2 v3 v4)
    where v1 = Vector4 1 0 0 0
          v2 = Vector4 0 1 0 0
          v3 = Vector4 0 0 1 0
          v4 = Vector4 0 0 0 1

instance Group (Product Matrix) where
  inverse = uncurry (/.) . adjugate `over` getProduct

type instance Scalar Matrix = Float

instance Module Matrix where
  s .* Matrix v1 v2 v3 v4 = Matrix (s .* v1) (s .* v2) (s .* v3) (s .* v4)
