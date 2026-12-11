{-# LANGUAGE OverloadedStrings #-}

module DC09.CipherSpec (spec) where

import DC09.Cipher (Key, encrypt, encryptWithVector, parseKey)
import DC09.Hex (decodeHex, encodeHex)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromLeft, fromRight, isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "AES in CBC mode" $ do
    it "ENC-01 reproduces the CBC examples F.2.1, F.2.3 and F.2.5 of NIST SP 800-38A" $
      [ encodeHex <$> encryptWithVector (key hexKey) nistVector nistPlainText
      | (hexKey, _, _) <- nistCases
      ]
        `shouldBe` [Just cipherText | (_, cipherText, _) <- nistCases]
    it "ENC-01 with a vector of zeros gives the first blocks of the ECB examples F.1.1, F.1.3 and F.1.5" $
      [ encodeHex . ByteString.take 16 <$> encrypt (key hexKey) nistPlainText
      | (hexKey, _, _) <- nistCases
      ]
        `shouldBe` [Just firstBlock | (_, _, firstBlock) <- nistCases]
    it "ENC-01 refuses a text whose length is not a multiple of 16" $
      encrypt (key "2B7E151628AED2A6ABF7158809CF4F3C") "short" `shouldBe` Nothing
  describe "keys" $ do
    it "ENC-04 reads 32, 48 and 64 hexadecimal digits in either case" $
      fmap (fmap show . parseKey) [Text.replicate 32 "a", Text.replicate 48 "B", Text.replicate 64 "0"]
        `shouldBe` fmap Right ["key of 128 bits", "key of 192 bits", "key of 256 bits"]
    it "ENC-04 reads a text key of 16, 24 or 32 characters after text:" $
      fmap
        (fmap show . parseKey)
        [ "text:" <> Text.replicate 16 "k"
        , "text:" <> Text.replicate 24 "k"
        , "text:" <> Text.replicate 32 "k"
        ]
        `shouldBe` fmap Right ["key of 128 bits", "key of 192 bits", "key of 256 bits"]
    it "ENC-04 refuses any other form and names the accepted forms without the value" $ do
      let given = "0123456789ABCDEF0123456789ABCDE" :: Text
          refused = parseKey given
      refused `shouldSatisfy` isLeft
      fromLeft "" refused `shouldSatisfy` \message ->
        "32, 48 or 64 hexadecimal digits" `Text.isInfixOf` message
          && not (given `Text.isInfixOf` message)
    it "ENC-04 refuses a text key of another length" $
      parseKey "text:short" `shouldSatisfy` isLeft

nistVector :: ByteString
nistVector = hex "000102030405060708090A0B0C0D0E0F"

nistPlainText :: ByteString
nistPlainText =
  hex
    "6BC1BEE22E409F96E93D7E117393172AAE2D8A571E03AC9C9EB76FAC45AF8E51\
    \30C81C46A35CE411E5FBC1191A0A52EFF69F2445DF4F9B17AD2B417BE66C3710"

-- | Key, CBC cipher text (F.2), first ECB block (F.1).
nistCases :: [(Text, ByteString, ByteString)]
nistCases =
  [
    ( "2B7E151628AED2A6ABF7158809CF4F3C"
    , "7649ABAC8119B246CEE98E9B12E9197D5086CB9B507219EE95DB113A917678B2\
      \73BED6B8E3C1743B7116E69E222295163FF1CAA1681FAC09120ECA307586E1A7"
    , "3AD77BB40D7A3660A89ECAF32466EF97"
    )
  ,
    ( "8E73B0F7DA0E6452C810F32B809079E562F8EAD2522C6B7B"
    , "4F021DB243BC633D7178183A9FA071E8B4D9ADA9AD7DEDF4E5E738763F69145A\
      \571B242012FB7AE07FA9BAAC3DF102E008B0E27988598881D920A9E64F5615CD"
    , "BD334F1D6E45F25FF712A214571FA5CC"
    )
  ,
    ( "603DEB1015CA71BE2B73AEF0857D77811F352C073B6108D72D9810A30914DFF4"
    , "F58C4C04D6E5F1BA779EABFB5F7BFBD69CFC4E967EDB808D679F777BC6702C7D\
      \39F23369A9D9BACFA530E26304231461B2EB05E2C39BE9FCDA6C19078C6A9D1B"
    , "F3EED1BDB5D2A03C064B5A7E3DB181F8"
    )
  ]

key :: Text -> Key
key text = fromRight (key "00000000000000000000000000000000") (parseKey text)

hex :: ByteString -> ByteString
hex = fromMaybe "" . decodeHex
