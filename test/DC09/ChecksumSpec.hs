module DC09.ChecksumSpec (spec) where

import DC09.Checksum (checksum)
import Data.ByteString.Char8 qualified as Char8
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
  describe "checksum" $
    it "CRC-01 gives 0xBB3D for 123456789, the CRC-16/ARC check value" $
      checksum (Char8.pack "123456789") `shouldBe` 0xBB3D
