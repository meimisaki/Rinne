{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}

module Graphics.Ray
( Ray (..)
, mkRay
, reflect
, refract
) where

import Rinne.Prelude

import Data.Vector3

data Ray = Ray
  { origin :: !Vector3F
  , direction :: !Vector3F }
  deriving (Show)

mkRay :: Vector3F -> Vector3F -> Ray
mkRay origin = Ray origin . normalize

reflect :: Vector3F -> Vector3F -> Vector3F
reflect dir norm = dir - 2 * dot dir norm .* norm

refract :: Vector3F -> Vector3F -> Float -> Maybe Vector3F
refract dir norm ior = undefined
