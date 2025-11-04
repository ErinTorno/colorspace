module Data.ColorSpace.RGBSpec where

import           Test.Hspec
import           Data.ColorSpace
import qualified Data.ColorSpace.Named as Named

spec :: Spec
spec = do
    convertToHSV

convertToHSV :: Spec
convertToHSV =
    describe "toColor @RGBA @HSVA" $ do
        it "should convert black" $ do
            toColor (Named.black @RGBA) `shouldBe` Named.black @HSVA
        it "should convert white" $ do
            toColor (Named.white @RGBA) `shouldBe` Named.white @HSVA
