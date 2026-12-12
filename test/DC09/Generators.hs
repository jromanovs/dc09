{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Generated frames and helpers that build frames by hand, shared by the
-- specs.
module DC09.Generators
  ( ValidFrame (..)
  , wire
  , wrongChecksum
  , sealedContent
  , testKey
  , otherKey
  , noon
  , header
  , hexNumber
  , sequenceOf
  ) where

import DC09.Checksum (checksum)
import DC09.Cipher (Key, encrypt, makeKey, parseKey)
import DC09.Frame
  ( Address (..)
  , ExtendedBlock (..)
  , Frame (..)
  , HexNumber
  , Kind (..)
  , Sequence
  , Token (..)
  , makeHexNumber
  , makeSequence
  )
import DC09.Hex (encodeHex, showHex)
import DC09.Timestamp (Timestamp, toTimestamp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Test.QuickCheck
  ( Arbitrary (..)
  , Gen
  , choose
  , elements
  , frequency
  , listOf
  , oneof
  , vectorOf
  )
import Prelude hiding (sequence)

-- | A frame the encoder accepts, with the key and the random bytes it is
-- encoded with.
data ValidFrame = ValidFrame {validFrame :: Frame, validKey :: Maybe Key, validRandom :: ByteString}
  deriving (Show)

instance Arbitrary ValidFrame where
  arbitrary = do
    choice <- choose (0 :: Int, 9)
    keyed <- elements [16, 24, 32] >>= \size -> makeKey . ByteString.pack <$> vectorOf size arbitrary
    random <- ByteString.pack <$> vectorOf 16 arbitrary
    address' <- genAddress
    data' <- genText True 60
    blocks <- take 3 <$> listOf genBlock
    stamp <- genTimestamp
    let event kind = Frame (Token kind False) address' data' blocks
        supervision kind = Frame (Token kind False) address' {sequence = zero} "" blocks
        nak =
          Frame
            (Token Nak False)
            (Address zero (Just (hexNumber "0")) (hexNumber "0") (hexNumber "0"))
            ""
            []
            (Just stamp)
        plain = case choice of
          0 -> event SiaDcs Nothing
          1 -> event AdmCid (Just stamp)
          2 -> supervision Null Nothing
          3 -> supervision Xnm (Just stamp)
          4 -> event Ack Nothing
          5 -> event Duh Nothing
          6 -> nak
          7 -> event Rsp Nothing
          _ -> event (Unknown "ABC-XYZ") Nothing
        encrypted = case choice of
          0 -> Just (event SiaDcs (Just stamp))
          1 -> Just (event AdmCid (Just stamp))
          2 -> Just (supervision Null (Just stamp))
          3 -> Just (supervision Xnm (Just stamp))
          4 -> Just (event Ack (Just stamp))
          _ -> Nothing
    useKey <- arbitrary
    pure $ case (useKey, keyed, encrypted) of
      (True, Just key, Just frame) -> ValidFrame (frame {token = (token frame) {encrypted = True}}) (Just key) random
      _ -> ValidFrame (unknownData plain) Nothing random
    where
      -- Everything after the first bracket of an unknown token is kept as it
      -- came; the generator gives it the form a plain frame would have.
      unknownData frame = case kind (token frame) of
        Unknown _ -> frame {dataBlock = dataBlock frame <> "]", extendedBlocks = [], timestamp = Nothing}
        _ -> frame

genAddress :: Gen Address
genAddress =
  Address . sequenceOf
    <$> choose (1, 9999)
    <*> oneof [pure Nothing, Just <$> genHex 1 6 `suchThatNot` "0"]
    <*> genHex 1 6
    <*> genHex 3 16
  where
    suchThatNot generator excluded = do
      value <- generator
      pure (if value == hexNumber excluded then hexNumber "1" else value)

genHex :: Int -> Int -> Gen HexNumber
genHex shortest longest = do
  size <- choose (shortest, longest)
  hexNumber . ByteString.pack <$> vectorOf size (elements (ByteString.unpack "0123456789ABCDEF"))

-- | Data of a data block or an extended data block: printable ASCII and
-- the assigned characters of Windows-1252 above 127.
genText :: Bool -> Int -> Gen ByteString
genText inDataBlock longest = do
  size <- choose (0, longest)
  text <-
    ByteString.pack <$> vectorOf size (frequency [(8, choose (0x20, 0x7E)), (1, choose (0x80, 0xFF))])
  let allowed byte =
        byte `notElem` [0x5B, 0x5D, 0x81, 0x8D, 0x8F, 0x90, 0x9D]
          && (inDataBlock || byte /= 0x7C)
      cleaned = ByteString.filter allowed text
  pure (if inDataBlock then ByteString.dropWhile (== 0x7C) cleaned else cleaned)

genBlock :: Gen ExtendedBlock
genBlock = ExtendedBlock <$> elements ['A' .. 'Z'] <*> genText False 30

genTimestamp :: Gen Timestamp
genTimestamp = do
  seconds <- choose (0, 60 * 60 * 24 * 365 * 50)
  pure (toTimestamp (addUTCTime (fromInteger seconds) (UTCTime (fromGregorian 2000 1 1) 0)))

-- | A frame on the wire around counted characters, with the checksum and
-- the length computed here, apart from the encoder.
wire :: ByteString -> ByteString
wire counted =
  "\n"
    <> showHex 4 (toInteger (checksum counted))
    <> "0"
    <> showHex 3 (toInteger (ByteString.length counted))
    <> counted
    <> "\r"

-- | The bytes of a frame with its checksum one higher (TX-05, CHK-08).
wrongChecksum :: ByteString -> ByteString
wrongChecksum bytes =
  ByteString.take 1 bytes
    <> showHex 4 (toInteger (checksum (ByteString.dropEnd 1 (ByteString.drop 9 bytes)) + 1))
    <> ByteString.drop 5 bytes

-- | Counted characters of an encrypted frame: the header, the bracket and
-- the given text encrypted with the key.
sealedContent :: Key -> ByteString -> ByteString -> ByteString
sealedContent key head' text = head' <> "[" <> encodeHex (fromMaybe "" (encrypt key text))

-- | Token and address of a frame by hand.
header :: ByteString -> ByteString
header token' = "\"" <> token' <> "\"0002R1L232#78919"

testKey :: Key
testKey = fromRight otherKey (parseKey "text:0123456789abcdef")

otherKey :: Key
otherKey = fromRight testKey (parseKey "000102030405060708090A0B0C0D0E0F")

noon :: UTCTime
noon = UTCTime (fromGregorian 2026 9 25) (secondsToDiffTime 51124)

zero :: Sequence
zero = sequenceOf 0

sequenceOf :: Int -> Sequence
sequenceOf number = fromMaybe (sequenceOf 0) (makeSequence (number `mod` 10000))

hexNumber :: ByteString -> HexNumber
hexNumber digits = fromMaybe (hexNumber "0") (makeHexNumber digits)
