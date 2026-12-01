{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import Rinne.Prelude

import Codec.Picture

import Data.Matrix
import Data.Quaternion
import Data.Vector3
import Data.Vector4

import Graphics.Camera
import Graphics.Color
import Graphics.Geometry
import Graphics.Internal
import Graphics.LightSampler
import Graphics.Material
import Graphics.Ray
import Graphics.Scene
import Graphics.Transform

cornellBox :: Scene
cornellBox = Scene objects [light] camera epsilon reflection 0
  where objects = [top, bottom, left, right, front, back, sphere]
        wall color = mkBlinnPhong (color *. 0.2) (color *. 0.4) zero zero
        top = Object (mkPlane (Vector3 (-3) 3 (-3)) (Vector3 6 0 0) (Vector3 0 0 6)) (wall white)
        bottom = Object (mkPlane (Vector3 (-3) (-3) 3) (Vector3 6 0 0) (Vector3 0 0 (-6))) (wall white)
        left = Object (mkPlane (Vector3 (-3) (-3) 3) (Vector3 0 0 (-6)) (Vector3 0 6 0)) (wall red)
        right = Object (mkPlane (Vector3 3 (-3) 3) (Vector3 0 6 0) (Vector3 0 0 (-6))) (wall blue)
        front = Object (mkPlane (Vector3 (-3) (-3) (-3)) (Vector3 6 0 0) (Vector3 0 6 0)) (wall white)
        back = Object (mkPlane (Vector3 (-3) (-3) 3) (Vector3 0 6 0) (Vector3 6 0 0)) (wall yellow)
        glossy color = mkBlinnPhong (color *. 0.2) (color *. 0.5) (one *. 0.7) 20
        sphere = Object (mkSphere (Vector3 0.55 (-2) 2) 1) (glossy white)
        light = Light (Vector3 0 (3 - epsilon) 0) (one *. 10) mkPointSampler
        --light = Light (Vector3 (-1.5) (3 - epsilon) (-1.5)) (one *. 10) (mkAreaSampler (Vector3 3 0 0) (Vector3 0 0 3))
        eye = Vector3 0 0 15
        target = Vector3 0 0 3
        up = Vector3 0 1 0
        field = 6
        camera = Camera eye target up field
        epsilon = 1e-5
        reflection = 3

main :: IO ()
main = writeBitmap "render.bmp" img
  where img = render cornellBox (512, 512) 1
