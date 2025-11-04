module Data.ColorSpace.Util where

import           Test.Hspec
import Data.ColorSpace.Named (NamedColor (namedColor))
import Data.ColorSpace (ToColor)

itShouldConvertAllNamedColors ::
    ( NamedColor "aqua" a, NamedColor "aqua" b
    , ToColor a b
    ) => proxy a -> proxy b -> Spec ()
itShouldConvertAllNamedColors a b = do
    it "should convert black" $ do
        toColor (namedColor a @"") `shouldBe` Named.black @HSVA
