{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE RecordWildCards #-}

module Graphics.LightSampler
( LightSampler
, mkPointSampler
, mkAreaSampler
) where

import Rinne.Prelude

import Data.Vector3

import Graphics.Internal
import Graphics.Ray

mkPointSampler :: LightSampler
mkPointSampler (Light {..}) position = do
  accum <- asks path
  let dir = normalize (position - source)
      decay = ((accum + distance position source) / 2) ^^ 2
      sample = LightSample (Ray source dir) (irradiance /. decay)
  return sample

mkAreaSampler :: Vector3F -> Vector3F -> LightSampler
mkAreaSampler xaxis yaxis (Light {..}) position = do
  x <- getRandom
  y <- getRandom
  accum <- asks path
  let point = source + xaxis *. x + yaxis *.y
      dir = normalize (position - point)
      decay = (accum + distance position point) ^^ 2
  return (LightSample (Ray point dir) (irradiance /. decay))
