{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

module Graphics.Scene
( Scene (..)
, intersect
, trace
, render
) where

import Rinne.Prelude

import Codec.Picture

import Control.DeepSeq
import Control.Parallel
import Control.Parallel.Strategies

import Data.Array
import Data.Vector3

import Graphics.Camera
import Graphics.Color
import Graphics.Internal
import Graphics.Ray

intersect :: Ray -> Trace (Maybe (Object, RaycastHit))
intersect ray@(Ray {..}) = do
  xs <- asks objects >>= mapM apply
  return (foldr nearest Nothing xs)
  where apply obj@(Object {..}) = do
          hit <- geometry ray
          return ((,) obj <$> hit)
        nearest Nothing acc = acc
        nearest now Nothing = now
        nearest now@(Just (_, x)) acc@(Just (_, y)) = if dx < dy then now else acc
          where dx = distance origin (position x)
                dy = distance origin (position y)

illuminate :: Ray -> Object -> RaycastHit -> Light -> Trace Color
illuminate ray obj@(Object {..}) hit@(RaycastHit {..}) light@(Light {..}) = do
  sample@(LightSample {..}) <- sampler light position
  let lightdir = negate (direction lightray)
  eps <- asks epsilon
  obstacle <- intersect (Ray (position + lightdir *. eps) lightdir)
  let visible = case obstacle of
        Nothing -> True
        Just (_, RaycastHit position1 _) -> dlight < dobstacle
          where dlight = distance position (origin lightray)
                dobstacle = distance position position1
  material ray hit (if visible then Just sample else Nothing)

trace :: Ray -> Trace Color
trace ray@(Ray {..}) = do
  refl <- asks reflection
  if refl <= 0
    then return black
    else local (\scene -> scene { reflection = refl - 1 }) $ do
      intersect ray >>= \case
        Nothing -> return black
        Just (obj, hit@(RaycastHit {..})) -> do
          accum <- asks path
          local (\scene -> scene { path = accum + distance origin position }) $ do
            xs <- asks lights >>= mapM (illuminate ray obj hit)
            return (sum xs)

mkRandomGen :: RandomGen g => g -> [g]
mkRandomGen g = let (a, b) = split g in a:mkRandomGen b

render :: Scene -> (Int, Int) -> Int -> Image PixelRGB8
render scene (width, height) iter = generateImage gen width height
  where raycast :: (Int, Int) -> Trace Ray
        raycast (x, y) = do
          Camera {..} <- asks camera
          let xaxis = normalize up `cross` zaxis
              yaxis = zaxis `cross` xaxis
              zaxis = normalize (eye - target)
              scale = field / fromIntegral width
              xbias = fromIntegral (x - width `div` 2) * scale
              ybias = fromIntegral (y - height `div` 2) * scale
              origin = target + xaxis *. xbias + yaxis *. ybias
              dir = normalize (origin - eye)
          return (Ray origin dir)
        xs = [0..width - 1]
        ys = [0..height - 1]
        rngs = take width (mkRandomGen (mkStdGen 0))
        zipped = force (xs, ys) `seq` rngs `seq` zip xs rngs
        cols = zipped `pseq` parMap rdeepseq drawcol zipped
        pixels = cols `pseq` join cols
        drawcol (x, rng) = runTrace (mapM (drawpixel x) ys) scene rng
        drawpixel x y = do
          zs <- replicateM iter (raycast (x, y) >>= trace)
          return (toRGB (sum zs /. fromIntegral iter))
        bitmap = listArray ((0, 0), (width - 1, height - 1)) pixels
        gen x y = PixelRGB8 (fromIntegral r) (fromIntegral g) (fromIntegral b)
          where (r, g, b) = bitmap ! (x, y)
