{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module Graphics.Color
( Color (..)
, pattern Color
, fromRGB, toRGB
, saturate
, black, white
, red, green, blue
, cyan, magenta, yellow
) where

import Rinne.Prelude

import Data.Vector3

newtype Color = MkColor { getColor :: Vector3F }
  deriving (Show, Eq, Ord, Module)

pattern Color r g b = MkColor (Vector3 r g b)

instance {-# OVERLAPPING #-} Semigroup (Sum Color) where
  (<>) = (+) `on` getColor . getSum

instance {-# OVERLAPPING #-} Monoid (Sum Color) where
  mempty = Sum (MkColor zero)

instance Group (Sum Color) where
  inverse = negate `over` getColor . getSum

instance Abelian (Sum Color) where

-- element-wise multiplication
instance {-# OVERLAPPING #-} Semigroup (Product Color) where
  Product x <> Product y = Product (Color (r1 * r2) (g1 * g2) (b1 * b2))
    where Color r1 g1 b1 = x
          Color r2 g2 b2 = y

instance {-# OVERLAPPING #-} Monoid (Product Color) where
  mempty = Product (Color one one one)

instance Group (Product Color) where
  inverse = fmap recip `over` getColor . getProduct

instance Abelian (Product Color) where

type instance Scalar Color = Float

fromRGB :: Int -> Int -> Int -> Color
fromRGB r g b = MkColor color
  where color = (/ 255) . fromIntegral <$> Vector3 r g b

toRGB :: Color -> (Int, Int, Int)
toRGB (saturate -> MkColor color) = (r, g, b)
  where Vector3 r g b = floor . (* 255) <$> color

saturate :: Color -> Color
saturate = fmap (clamp zero one) `over` getColor

black :: Color
black = Color zero zero zero

white :: Color
white = Color one one one

red :: Color
red = Color one zero zero

green :: Color
green = Color zero one zero

blue :: Color
blue = Color zero zero one

cyan :: Color
cyan = Color zero one one

magenta :: Color
magenta = Color one zero one

yellow :: Color
yellow = Color one one zero
