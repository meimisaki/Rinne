{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RecordWildCards #-}

module Graphics.Material
( Material
, mkBlinnPhong
) where

import Rinne.Prelude

import Graphics.Color
import Graphics.Internal
import Graphics.Ray
import Graphics.Scene

-- TODO: sample material color at hit position

mkBlinnPhong :: Color -> Color -> Color -> Float -> Material
mkBlinnPhong ambient diffuse specular shininess = \viewray (RaycastHit {..}) sample -> do
  let base = case sample of
        Nothing -> black
        Just (LightSample {..}) -> color * irradiance
          where lambertian = max 0 (dot lightdir normal)
                lightdir = negate (direction lightray)
                viewdir = negate (direction viewray)
                halfdir = normalize (lightdir + viewdir)
                angle = max 0 (dot halfdir normal)
                color = diffuse *. lambertian + specular *. (angle ** shininess)
  eps <- asks epsilon
  let dir = normalize (reflect (direction viewray) normal)
      ray = Ray (position + dir *. eps) dir
  refl <- trace ray
  return (base + diffuse * specular * refl)
