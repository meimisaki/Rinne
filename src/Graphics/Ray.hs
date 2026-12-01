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
  { origin :: !Vector3
  , direction :: !Vector3 }
  deriving (Show)

mkRay :: Vector3 -> Vector3 -> Ray
mkRay origin = Ray origin . normalize

reflect :: Vector3 -> Vector3 -> Vector3
reflect dir norm = dir - 2 * dot dir norm .* norm

refract :: Vector3 -> Vector3 -> Float -> Maybe Vector3
refract dir norm ior = undefined
