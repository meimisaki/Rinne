{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}

module Graphics.Geometry
( Geometry
, mkSphere
, mkTriangle
, mkPlane
) where

import Rinne.Prelude

import Data.Vector3
import Graphics.Internal
import Graphics.Ray
import Graphics.Transform

mkSphere :: Vector3F -> Float -> Geometry
mkSphere !center !radius (Ray origin dir) = if delta > 0 && len > 0
  then return (Just (RaycastHit position normal))
  else return Nothing
  where v = origin - center
        b = 2 * dot dir v
        c = dot v v - radius ^^ 2
        delta = b ^^ 2 - 4 * c
        len = (-b - signum c * sqrt delta) / 2
        position = origin + dir *. len
        normal = normalize (position - center)

mkTriangle :: Vector3F -> Vector3F -> Vector3F -> Geometry
mkTriangle !p0 !p1 !p2 = \(Ray origin dir) -> do
  eps <- asks epsilon
  let denom = dot dir normal
      len = if abs denom > eps
        then dot (p2 - origin) normal / denom
        else denom
      position = origin + dir *. len
      Vector3 x y z = transformPoint coord (position - p2)
  if len > 0 && -eps < x && -eps < y && x + y < 1 && abs z < eps
    then return (Just (RaycastHit position normal))
    else return Nothing
  where xaxis = p0 - p2
        yaxis = p1 - p2
        normal = normalize (xaxis `cross` yaxis)
        coord = recip (mkCoordSystem xaxis yaxis normal)

mkPlane :: Vector3F -> Vector3F -> Vector3F -> Geometry
mkPlane !origin !xaxis !yaxis = \ray -> lower ray >>= maybe (upper ray) (return . Just)
  where lower = mkTriangle origin (origin + xaxis) (origin + yaxis)
        upper = mkTriangle (origin + yaxis) (origin + xaxis) (origin + xaxis + yaxis)
