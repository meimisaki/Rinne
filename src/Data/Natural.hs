{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Data.Natural
( module GHC.TypeLits
, SNat (..)
, toNat
) where

import Rinne.Prelude

import Data.Proxy
import GHC.TypeLits
import Unsafe.Coerce

data SNat :: Nat -> * where
  Zero :: SNat 0
  Succ :: SNat n -> SNat (n + 1)

toNat :: KnownNat n => proxy n -> SNat n
toNat = go . natVal
  where go :: Integer -> SNat m
        go 0 = unsafeCoerce Zero
        go n = unsafeCoerce (Succ (go (n - 1)))
