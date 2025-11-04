module Data.ColorSpace.Named where

import           GHC.TypeLits
import           Data.Data    (Proxy(Proxy))

import           Data.ColorSpace.Types

-- | A color constant in a given colorspace associated with a name
class NamedColor a (name :: Symbol) where
    -- | Given a color name, returns the associated color constant
    namedColor :: proxy name -> a

-----------------------
-- HTML basic colors --
-----------------------

aqua :: NamedColor a "aqua" => a
aqua = namedColor (Proxy @"aqua")

black :: NamedColor a "black" => a
black = namedColor (Proxy @"black")

blue :: NamedColor a "blue" => a
blue = namedColor (Proxy @"blue")

fuchsia :: NamedColor a "fuchsia" => a
fuchsia = namedColor (Proxy @"fuchsia")

gray :: NamedColor a "gray" => a
gray = namedColor (Proxy @"gray")

green :: NamedColor a "green" => a
green = namedColor (Proxy @"green")

lime :: NamedColor a "lime" => a
lime = namedColor (Proxy @"lime")

maroon :: NamedColor a "maroon" => a
maroon = namedColor (Proxy @"maroon")

navy :: NamedColor a "navy" => a
navy = namedColor (Proxy @"navy")

olive :: NamedColor a "olive" => a
olive = namedColor (Proxy @"olive")

purple :: NamedColor a "purple" => a
purple = namedColor (Proxy @"purple")

red :: NamedColor a "red" => a
red = namedColor (Proxy @"red")

silver :: NamedColor a "silver" => a
silver = namedColor (Proxy @"silver")

teal :: NamedColor a "teal" => a
teal = namedColor (Proxy @"teal")

white :: NamedColor a "white" => a
white = namedColor (Proxy @"white")

yellow :: NamedColor a "yellow" => a
yellow = namedColor (Proxy @"yellow")

---------------
-- Instances --
---------------

instance NamedColor HSLA "aqua"    where namedColor _ = HSLA 180 1 0.5 1
instance NamedColor HSVA "aqua"    where namedColor _ = HSVA 180 1 1 1
instance NamedColor RGBA "aqua"    where namedColor _ = RGBA 0 1 1 1

instance NamedColor HSLA "black"   where namedColor _ = HSLA 0 0 0 1
instance NamedColor HSVA "black"   where namedColor _ = HSVA 0 0 0 1
instance NamedColor RGBA "black"   where namedColor _ = RGBA 0 0 0 1

instance NamedColor HSLA "blue"    where namedColor _ = HSLA 240 1 0.5 1
instance NamedColor HSVA "blue"    where namedColor _ = HSVA 240 1 1 1
instance NamedColor RGBA "blue"    where namedColor _ = RGBA 0 0 1 1

instance NamedColor HSLA "fuchsia" where namedColor _ = HSLA 300 1 0.5 1
instance NamedColor HSVA "fuchsia" where namedColor _ = HSVA 300 1 1 1
instance NamedColor RGBA "fuchsia" where namedColor _ = RGBA 1 0 1 1

instance NamedColor HSLA "gray"    where namedColor _ = HSLA 0 0 0.5 1
instance NamedColor HSVA "gray"    where namedColor _ = HSVA 0 0 0.5 1
instance NamedColor RGBA "gray"    where namedColor _ = RGBA 0.5 0.5 0.5 1

instance NamedColor HSLA "green"   where namedColor _ = HSLA 120 1 0.25 1
instance NamedColor HSVA "green"   where namedColor _ = HSVA 120 1 0.5 1
instance NamedColor RGBA "green"   where namedColor _ = RGBA 0 0.5 0 1

instance NamedColor HSLA "lime"    where namedColor _ = HSLA 120 1 0.5 1
instance NamedColor HSVA "lime"    where namedColor _ = HSVA 120 1 1 1
instance NamedColor RGBA "lime"    where namedColor _ = RGBA 0 1 0 1

instance NamedColor HSLA "maroon"  where namedColor _ = HSLA 0 1 0.25 1
instance NamedColor HSVA "maroon"  where namedColor _ = HSVA 0 1 0.5 1
instance NamedColor RGBA "maroon"  where namedColor _ = RGBA 0.5 0 0 1

instance NamedColor HSLA "navy"    where namedColor _ = HSLA 240 1 0.25 1
instance NamedColor HSVA "navy"    where namedColor _ = HSVA 240 1 0.5 1
instance NamedColor RGBA "navy"    where namedColor _ = RGBA 0 0 0.5 1

instance NamedColor HSLA "olive"   where namedColor _ = HSLA 60 0 0.25 1
instance NamedColor HSVA "olive"   where namedColor _ = HSVA 60 0 0.5 1
instance NamedColor RGBA "olive"   where namedColor _ = RGBA 0.5 0.5 0 1

instance NamedColor HSLA "purple"  where namedColor _ = HSLA 300 1 0.25 1
instance NamedColor HSVA "purple"  where namedColor _ = HSVA 300 1 0.5 1
instance NamedColor RGBA "purple"  where namedColor _ = RGBA 0.5 0 0.5 1

instance NamedColor HSLA "red"     where namedColor _ = HSLA 0 1 0.5 1
instance NamedColor HSVA "red"     where namedColor _ = HSVA 0 1 1 1
instance NamedColor RGBA "red"     where namedColor _ = RGBA 1 0 0 1

instance NamedColor HSLA "silver"  where namedColor _ = HSLA 0 0 0.75 1
instance NamedColor HSVA "silver"  where namedColor _ = HSVA 0 0 0.75 1
instance NamedColor RGBA "silver"  where namedColor _ = RGBA 0.75 0.75 0.75 1

instance NamedColor HSLA "teal"    where namedColor _ = HSLA 180 1 0.25 1
instance NamedColor HSVA "teal"    where namedColor _ = HSVA 180 1 0.5 1
instance NamedColor RGBA "teal"    where namedColor _ = RGBA 0 0.5 0.5 1

instance NamedColor HSLA "white"   where namedColor _ = HSLA 0 0 1 1
instance NamedColor HSVA "white"   where namedColor _ = HSVA 0 0 1 1
instance NamedColor RGBA "white"   where namedColor _ = RGBA 1 1 1 1

instance NamedColor HSLA "yellow"  where namedColor _ = HSLA 60 0 0.5 1
instance NamedColor HSVA "yellow"  where namedColor _ = HSVA 60 0 1 1
instance NamedColor RGBA "yellow"  where namedColor _ = RGBA 1 1 0 1