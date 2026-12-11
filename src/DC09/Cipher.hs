{-# LANGUAGE OverloadedStrings #-}

-- | AES in CBC mode and the keys it takes (SPECIFICATION.md, section 4).
-- The only module that knows the cipher library.
module DC09.Cipher (Key, keyLength, makeKey, parseKey, keyForms, encrypt, encryptWithVector, decrypt) where

import Crypto.Cipher.AES (AES128, AES192, AES256)
import Crypto.Cipher.Types (BlockCipher, Cipher (cipherInit), cbcDecrypt, cbcEncrypt, makeIV)
import Crypto.Error (CryptoFailable, maybeCryptoError)
import DC09.Hex (decodeHex)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isAscii, isPrint)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)

-- | An AES key of 16, 24 or 32 bytes. 'show' gives its length and never
-- its value, so that no message can carry it (RCV-07).
newtype Key = Key ByteString
  deriving (Eq)

instance Show Key where
  show key = "key of " <> show (8 * keyLength key) <> " bits"

-- | The length in bytes.
keyLength :: Key -> Int
keyLength (Key bytes) = ByteString.length bytes

-- | A key from its bytes, when there are 16, 24 or 32.
makeKey :: ByteString -> Maybe Key
makeKey bytes
  | ByteString.length bytes `elem` [16, 24, 32] = Just (Key bytes)
  | otherwise = Nothing

-- | A key as a user gives it: 32, 48 or 64 hexadecimal digits, or @text:@
-- and 16, 24 or 32 characters (ENC-04). The refusal names the accepted
-- forms and never repeats the value.
parseKey :: Text -> Either Text Key
parseKey given = maybe (Left keyForms) Right $ case Text.stripPrefix "text:" given of
  Just text
    | Text.all (\c -> isAscii c && isPrint c) text -> makeKey (encodeUtf8 text)
    | otherwise -> Nothing
  Nothing
    | any ((== EQ) . Text.compareLength given) [32, 48, 64] -> decodeHex (encodeUtf8 given) >>= makeKey
    | otherwise -> Nothing

-- | The accepted forms of a key, for messages.
keyForms :: Text
keyForms = "a key is 32, 48 or 64 hexadecimal digits, or text: followed by 16, 24 or 32 characters"

-- | AES-CBC with an initialisation vector of zeros (ENC-01); 'Nothing'
-- when the length is not a multiple of 16.
encrypt :: Key -> ByteString -> Maybe ByteString
encrypt key = encryptWithVector key zeros

-- | AES-CBC with the given initialisation vector, for the published
-- examples, which use one that is not zero.
encryptWithVector :: Key -> ByteString -> ByteString -> Maybe ByteString
encryptWithVector = cbc Encrypt

-- | The inverse of 'encrypt'.
decrypt :: Key -> ByteString -> Maybe ByteString
decrypt key = cbc Decrypt key zeros

data Direction = Encrypt | Decrypt

zeros :: ByteString
zeros = ByteString.replicate 16 0

cbc :: Direction -> Key -> ByteString -> ByteString -> Maybe ByteString
cbc direction (Key bytes) vector input
  | ByteString.length input `mod` 16 /= 0 = Nothing
  | otherwise = case ByteString.length bytes of
      16 -> run (cipherInit bytes :: CryptoFailable AES128)
      24 -> run (cipherInit bytes :: CryptoFailable AES192)
      _ -> run (cipherInit bytes :: CryptoFailable AES256)
  where
    run :: (BlockCipher c) => CryptoFailable c -> Maybe ByteString
    run initialised = do
      cipher <- maybeCryptoError initialised
      start <- makeIV vector
      pure $ case direction of
        Encrypt -> cbcEncrypt cipher start input
        Decrypt -> cbcDecrypt cipher start input
