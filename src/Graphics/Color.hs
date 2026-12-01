{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Graphics.Color
( Color (..)
, fromRGB, toRGB
, saturate
, black, white
, red, green, blue
, cyan, magenta, yellow
) where

import Rinne.Prelude

data Color = Color !Float !Float !Float
  deriving (Show, Eq, Ord)

instance {-# OVERLAPPING #-} Semigroup (Sum Color) where
  Sum x <> Sum y = Sum (Color (r1 + r2) (g1 + g2) (b1 + b2))
    where Color r1 g1 b1 = x
          Color r2 g2 b2 = y

instance {-# OVERLAPPING #-} Monoid (Sum Color) where
  mempty = Sum (Color 0 0 0)

instance Group (Sum Color) where
  inverse (Sum (Color r g b)) = Sum (Color (-r) (-g) (-b))

instance Abelian (Sum Color) where

-- element-wise multiplication
instance {-# OVERLAPPING #-} Semigroup (Product Color) where
  Product x <> Product y = Product (Color (r1 * r2) (g1 * g2) (b1 * b2))
    where Color r1 g1 b1 = x
          Color r2 g2 b2 = y

instance {-# OVERLAPPING #-} Monoid (Product Color) where
  mempty = Product (Color 1 1 1)

instance Group (Product Color) where
  inverse (Product (Color r g b)) = Product (Color (recip r) (recip g) (recip b))

instance Abelian (Product Color) where

type instance Scalar Color = Float

instance Module Color where
  {-# INLINE (.*) #-}
  s .* Color r g b = Color (s * r) (s * g) (s * b)

fromRGB :: Int -> Int -> Int -> Color
fromRGB r g b = Color (convert r) (convert g) (convert b)
  where convert = (/ 255) . fromIntegral

toRGB :: Color -> (Int, Int, Int)
toRGB (saturate -> Color r g b) = (quantize r, quantize g, quantize b)
  where quantize = floor . (* 255)

saturate :: Color -> Color
saturate (Color r g b) = Color (aux r) (aux g) (aux b)
  where aux = clamp 0 1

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
