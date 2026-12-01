{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE FlexibleContexts #-}

module Graphics.Transform
( Transform (..)
, mkCoordSystem
, mkRotation
, mkScaling
, mkTranslation
, decompose
, transform
, transformPoint
, transformVector
) where

import Rinne.Prelude

import Data.Matrix
import Data.Quaternion
import Data.Vector3
import Data.Vector4

data Transform = Transform
  { rotation :: Quaternion
  , scaling :: Vector3
  , translation :: Vector3 }
  deriving (Show)

mkCoordSystem :: Vector3 -> Vector3 -> Vector3 -> Matrix
mkCoordSystem x y z = Matrix
  (Vector4 m11 m12 m13 zero)
  (Vector4 m21 m22 m23 zero)
  (Vector4 m31 m32 m33 zero)
  (Vector4 zero zero zero one)
  where Vector3 m11 m21 m31 = x
        Vector3 m12 m22 m32 = y
        Vector3 m13 m23 m33 = z

mkRotation :: Quaternion -> Matrix
mkRotation (Quaternion x y z w) = Matrix v1 v2 v3 v4
  where x2 = x + x
        y2 = y + y
        z2 = z + z
        xx2 = x * x2
        yy2 = y * y2
        zz2 = z * z2
        xy2 = x * y2
        xz2 = x * z2
        yz2 = y * z2
        wx2 = w * x2
        wy2 = w * y2
        wz2 = w * z2
        m11 = one - yy2 - zz2
        m21 = xy2 + wz2
        m31 = xz2 - wy2
        m12 = xy2 - wz2
        m22 = one - xx2 - zz2
        m32 = yz2 + wx2
        m13 = xz2 + wy2
        m23 = yz2 - wx2
        m33 = one - xx2 - yy2
        v1 = Vector4 m11 m12 m13 zero
        v2 = Vector4 m21 m22 m23 zero
        v3 = Vector4 m31 m32 m33 zero
        v4 = Vector4 zero zero zero one

mkScaling :: Vector3 -> Matrix
mkScaling (Vector3 sx sy sz) = Matrix
  (Vector4 sx zero zero zero)
  (Vector4 zero sy zero zero)
  (Vector4 zero zero sz zero)
  (Vector4 zero zero zero one)

mkTranslation :: Vector3 -> Matrix
mkTranslation (Vector3 tx ty tz) = Matrix
  (Vector4 one zero zero tx)
  (Vector4 zero one zero ty)
  (Vector4 zero zero one tz)
  (Vector4 zero zero zero one)

decompose :: Matrix -> Transform
decompose m@(Matrix v1 v2 v3 _) = Transform rotation scaling translation
  where Vector4 m11 m12 m13 tx = v1
        Vector4 m21 m22 m23 ty = v2
        Vector4 m31 m32 m33 tz = v3
        xaxis = Vector3 m11 m21 m31
        yaxis = Vector3 m12 m22 m32
        zaxis = Vector3 m13 m23 m33
        sx = magnitude xaxis
        sy = magnitude yaxis
        sz = (if determinant m < zero then negate else id) (magnitude zaxis)
        Vector3 r11 r21 r31 = xaxis /. sx
        Vector3 r12 r22 r32 = yaxis /. sy
        Vector3 r13 r23 r33 = zaxis /. sz
        trace = r11^^2 + r22^^2 + r33^^2 + one
        (rx, ry, rz, rw) = undefined
        rotation = Quaternion rx ry rz rw
        scaling = Vector3 sx sy sz
        translation = Vector3 tx ty tz

{-# INLINE transform #-}
transform :: Matrix -> Vector4 -> Vector4
transform (Matrix v1 v2 v3 v4) u = Vector4 x y z w
  where x = v1 `dot` u
        y = v2 `dot` u
        z = v3 `dot` u
        w = v4 `dot` u

{-# INLINE transformPoint #-}
transformPoint :: Matrix -> Vector3 -> Vector3
transformPoint m = homoDiv . transform m . mkPoint

{-# INLINE transformVector #-}
transformVector :: Matrix -> Vector3 -> Vector3
transformVector m = homoDiv . transform m . mkVector
