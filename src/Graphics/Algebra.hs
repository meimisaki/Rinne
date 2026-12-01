{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}

module Graphics.Algebra
( Vec2, Vec3, Vec4, Mat3, Mat4
, pattern Vec2
, pattern Vec3
, pattern Vec4
, pattern Mat3
, pattern Mat4
, cross
, homoDiv
) where

import Rinne.Prelude

import Data.Matrix
import Data.Vector

type Vec2 = Vector 2 Float
type Vec3 = Vector 3 Float
type Vec4 = Vector 4 Float
type Mat3 = Matrix 3 3 Float
type Mat4 = Matrix 4 4 Float

pattern Vec2 x y = VCon x (VCon y VNil)
pattern Vec3 x y z = VCon x (VCon y (VCon z VNil))
pattern Vec4 x y z w = VCon x (VCon y (VCon z (VCon w VNil)))
pattern Mat3 v1 v2 v3 = Matrix (Vec3 v1 v2 v3)
pattern Mat4 v1 v2 v3 v4 = Matrix (Vec4 v1 v2 v3 v4)

infix 8 `cross`
cross :: Vec3 -> Vec3 -> Vec3
Vec3 x1 y1 z1 `cross` Vec3 x2 y2 z2 = Vec3 x y z
  where x = y1 * z2 - y2 * z1
        y = z1 * x2 - z2 * x1
        z = x1 * y2 - x2 * y1

homoDiv :: Vec4 -> Vec3
homoDiv (Vec4 x y z w)
  | w == zero = Vec3 x y z
  | otherwise = Vec3 x y z /. w
