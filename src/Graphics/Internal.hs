{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Graphics.Internal
( module Control.Monad.Random
, module Control.Monad.Reader
, TraceT, Trace
, runTraceT, runTrace
, RaycastHit (..)
, LightSample (..)
, Scene (..)
, Object (..)
, Light (..)
, Geometry
, Material
, LightSampler
) where

import Rinne.Prelude

import Control.Monad.Random
import Control.Monad.Reader

import Data.Functor.Identity
import Data.Vector3

import Graphics.Camera
import Graphics.Color
import Graphics.Ray

newtype TraceT m a = TraceT { unTraceT :: ReaderT Scene (RandT StdGen m) a }
  deriving (Functor, Applicative, Monad, MonadReader Scene, MonadRandom)

type Trace a = TraceT Identity a

runTraceT :: Monad m => TraceT m a -> Scene -> StdGen -> m a
runTraceT trace scene = evalRandT (runReaderT (unTraceT trace) scene)

runTrace :: Trace a -> Scene -> StdGen -> a
runTrace trace scene gen = runIdentity (runTraceT trace scene gen)

data RaycastHit = RaycastHit
  { position :: !Vector3F
  , normal :: !Vector3F }
  deriving (Show)

data LightSample = LightSample
  { lightray :: !Ray
  , irradiance :: !Color }
  deriving (Show)

data Scene = Scene
  { objects :: [Object]
  , lights :: [Light]
  , camera :: Camera
  , epsilon :: Float
  , reflection :: Int
  , path :: Float }

data Object = Object
  { geometry :: Geometry
  , material :: Material }

data Light = Light
  { source :: !Vector3F
  , irradiance :: !Color
  , sampler :: LightSampler }

type Geometry = Ray -> Trace (Maybe RaycastHit)

type Material = Ray -> RaycastHit -> Maybe LightSample -> Trace Color

type LightSampler = Light -> Vector3F -> Trace LightSample
