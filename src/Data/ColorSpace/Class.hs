module Data.ColorSpace.Class
    ( ClampColor(..)
    , ToColor(..)
    ) where

-- | Converts a color from one colorspace to another
--
-- Not all colorspaces can represent all colors, and conversions between such colorspaces are lossy
class ToColor a b where
    -- | Converts a color from one colorspace to another
    toColor :: a -> b

instance ToColor a a where
    toColor = id

-- | Functions for clamping colors components to valid values
class ClampColor a where
    -- | Are all components composing this color valid?
    isInBounds :: a -> Bool

    -- | Restricts all components in a color to valid values
    clampColor :: a -> a