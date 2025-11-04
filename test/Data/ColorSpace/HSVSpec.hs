module Data.ColorSpace.HSVSpec where

import           Test.Hspec
import           Data.ColorSpace
import qualified Data.ColorSpace.Named as Named

spec :: Spec
spec = do
    convertToHSV

convertToHSV :: Spec
convertToHSV =
    describe "toColor @HSVA @RGBA" $ do
        it "should convert black" $ do
            toColor (Named.black @HSVA) `shouldBe` Named.black @RGBA
        it "should convert white" $ do
            toColor (Named.white @HSVA) `shouldBe` Named.white @RGBA
