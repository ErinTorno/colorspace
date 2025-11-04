module Data.ColorSpace.Linear where

-- See https://entropymine.com/imageworsener/srgbformula/ for formulas used

-- | Converts a linear RGB component to sRGB
linearToSRGB :: (Floating f, Ord f) => f -> f
linearToSRGB f
    | f <= 0         = f
    | f <= 0.0031308 = f * 12.92
    | otherwise      = (1.055 * (f ** (1 / 2.4))) - 0.055

-- | Converts an sRGB component to linear RGB
srgbToLinear :: (Floating f, Ord f) => f -> f
srgbToLinear f
    | f <= 0         = f
    | f <= 0.04045   = f / 12.92
    | otherwise      = ((f + 0.055) / 1.055) ** 2.4