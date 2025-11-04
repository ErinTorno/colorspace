{-# LANGUAGE DeriveAnyClass #-}

module Data.ColorSpace.Types where

import           Control.DeepSeq
import           Data.Fixed      (mod')
import           Data.Ord        (clamp)
import           GHC.Generics

import           Data.ColorSpace.Class
import           Data.ColorSpace.Linear (linearToSRGB, srgbToLinear)

----------
-- HSLA --
----------

data HSLA = HSLA
    { hue        :: {-# UNPACK #-} !Float
    , saturation :: {-# UNPACK #-} !Float
    , light      :: {-# UNPACK #-} !Float
    , alpha      :: {-# UNPACK #-} !Float
    } deriving (Eq, Generic, NFData, Ord, Read, Show)

instance ClampColor HSLA where
    isInBounds :: HSLA -> Bool
    isInBounds hsl = hsl.hue        >= 0 && hsl.hue        <  360
                  && hsl.saturation >= 0 && hsl.saturation <= 1
                  && hsl.light      >= 0 && hsl.light      <= 1
                  && hsl.alpha      >= 0 && hsl.alpha      <= 1

    clampColor hsl = HSLA (clamp (0, 360) hsl.hue) (clamp (0, 1) hsl.saturation) (clamp (0, 1) hsl.light) (clamp (0, 1) hsl.alpha)

instance HSLA `ToColor` HSVA where
    toColor hsl = HSVA {hue = hsl.hue, alpha = hsl.alpha, ..}
        where value      = hsl.light + hsl.saturation * min hsl.light (1 - hsl.light)
              saturation = if value <= 0 then 0 else 2 * (1 - hsl.light / value)

instance HSLA `ToColor` LinearRGBA where
    toColor = toColor . toColor @_ @RGBA

instance HSLA `ToColor` RGBA where
    toColor = toColor . toColor @_ @HSVA

----------
-- HSVA --
----------

data HSVA = HSVA
    { hue        :: {-# UNPACK #-} !Float
    , saturation :: {-# UNPACK #-} !Float
    , value      :: {-# UNPACK #-} !Float
    , alpha      :: {-# UNPACK #-} !Float
    } deriving (Eq, Generic, NFData, Ord, Read, Show)

instance ClampColor HSVA where
    isInBounds hsv = hsv.hue        >= 0 && hsv.hue        <  360
                  && hsv.saturation >= 0 && hsv.saturation <= 1
                  && hsv.value      >= 0 && hsv.value      <= 1
                  && hsv.alpha      >= 0 && hsv.alpha      <= 1

    clampColor hsv = HSVA (clamp (0, 360) hsv.hue) (clamp (0, 1) hsv.saturation) (clamp (0, 1) hsv.value) (clamp (0, 1) hsv.alpha)

instance HSVA `ToColor` HSLA where
    toColor hsv = HSLA {hue = hsv.hue, alpha = hsv.alpha, ..}
        where light      = hsv.value * (1 - hsv.saturation / 2)
              saturation = if   light <= 0 || light >= 1
                           then 0
                           else (hsv.value - light) / min light (1 - light)

instance HSVA `ToColor` LinearRGBA where
    toColor = toColor . toColor @_ @RGBA

instance HSVA `ToColor` RGBA where
    toColor hsv =
        let hueDiv = hsv.hue / 60.0
            hi = floor hueDiv `mod` (6 :: Int)
            f  = hueDiv - fromIntegral (floor @_ @Int hueDiv)
            v  = hsv.value
            p  = hsv.value * (1 - hsv.saturation)
            q  = hsv.value * (1 - f * hsv.saturation)
            t  = hsv.value * (1 - (1 - f) * hsv.saturation)
         in case hi of
            0 -> RGBA v t p hsv.alpha
            1 -> RGBA q v p hsv.alpha
            2 -> RGBA p v t hsv.alpha
            3 -> RGBA p q v hsv.alpha
            4 -> RGBA t p v hsv.alpha
            _ -> RGBA v p q hsv.alpha

----------
-- RGBA --
----------

data RGBA = RGBA
    { red   :: {-# UNPACK #-} !Float
    , green :: {-# UNPACK #-} !Float
    , blue  :: {-# UNPACK #-} !Float
    , alpha :: {-# UNPACK #-} !Float
    } deriving (Eq, Generic, NFData, Ord, Read, Show)

instance ClampColor RGBA where
    isInBounds rgb = rgb.red   >= 0 && rgb.red   <= 1
                  && rgb.green >= 0 && rgb.green <= 1
                  && rgb.blue  >= 0 && rgb.blue  <= 1
                  && rgb.alpha >= 0 && rgb.alpha <= 1

    clampColor rgb = RGBA (clamp (0, 360) rgb.red) (clamp (0, 1) rgb.green) (clamp (0, 1) rgb.blue) (clamp (0, 1) rgb.alpha)

instance RGBA `ToColor` HSLA where
    toColor = toColor . toColor @_ @HSVA

instance RGBA `ToColor` HSVA where
    toColor rgb =
        let maxComp = max rgb.red $ max rgb.green rgb.blue
            minComp = min rgb.red $ max rgb.green rgb.blue
            delta   = maxComp - minComp
            hueM    = if | delta == 0           -> 0
                         | maxComp == rgb.red   -> (rgb.green - rgb.blue ) / delta
                         | maxComp == rgb.green -> (rgb.blue  - rgb.red  ) / delta + 2
                         | otherwise            -> (rgb.red   - rgb.green) / delta + 4
            hue        = (hueM * 60) `mod'` 360
            saturation = if maxComp == 0 then 0 else 1 - minComp / maxComp
            value      = maxComp
            alpha      = rgb.alpha
         in HSVA {..}

instance RGBA `ToColor` LinearRGBA where
    toColor rgb = LinearRGBA {..}
        where red   = srgbToLinear rgb.red
              blue  = srgbToLinear rgb.blue
              green = srgbToLinear rgb.green
              alpha = srgbToLinear rgb.alpha

----------------
-- LinearRGBA --
----------------

data LinearRGBA = LinearRGBA
    { red   :: {-# UNPACK #-} !Float
    , green :: {-# UNPACK #-} !Float
    , blue  :: {-# UNPACK #-} !Float
    , alpha :: {-# UNPACK #-} !Float
    } deriving (Eq, Generic, NFData, Ord, Read, Show)

instance ClampColor LinearRGBA where
    isInBounds rgb = rgb.red   <= 1
                  && rgb.green <= 1
                  && rgb.blue  <= 1
                  && rgb.alpha <= 1

    clampColor rgb = LinearRGBA (max 0 rgb.red) (max 0 rgb.green) (max 0 rgb.blue) (max 0 rgb.alpha)

instance LinearRGBA `ToColor` HSLA where
    toColor = toColor . toColor @_ @RGBA

instance LinearRGBA `ToColor` HSVA where
    toColor = toColor . toColor @_ @RGBA

instance LinearRGBA `ToColor` RGBA where
    toColor rgb = RGBA {..}
        where red   = linearToSRGB rgb.red
              blue  = linearToSRGB rgb.blue
              green = linearToSRGB rgb.green
              alpha = linearToSRGB rgb.alpha