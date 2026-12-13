-- | Frames read from a TCP stream (SPECIFICATION.md, RCV-11).
module DC09.Stream (splitFrames) where

import DC09.Hex (hexValue)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (isJust)
import Data.Word (Word8)

-- | The complete frames at the start of the bytes received so far, and the
-- bytes to keep for the next read. Bytes before a line feed are skipped,
-- and so is a line feed not followed by a length header. A frame ends at
-- the carriage return its length field points to; when the byte there is
-- something else, at the first carriage return, so that the decoder
-- refuses the length. Each decision waits for the bytes it depends on, so
-- the frames do not depend on how the stream is cut into reads.
splitFrames :: ByteString -> ([ByteString], ByteString)
splitFrames bytes = case ByteString.elemIndex lineFeed bytes of
  Nothing -> ([], ByteString.empty)
  Just start ->
    let candidate = ByteString.drop start bytes
     in case frameEnd candidate of
          Nothing -> ([], candidate)
          Just end
            | end > 0 ->
                let (frame, rest) = ByteString.splitAt end candidate
                    (frames, kept) = splitFrames rest
                 in (frame : frames, kept)
            | otherwise -> splitFrames (ByteString.drop 1 candidate)

-- | Where the frame at the start ends, 'Nothing' to wait for more bytes, 0
-- to skip a line feed that starts no frame: one not followed by four
-- hexadecimal digits, @0@ and three more, such as noise or the line feed a
-- frame ended by a carriage return and a line feed leaves.
frameEnd :: ByteString -> Maybe Int
frameEnd candidate
  | not (and (zipWith ($) header (ByteString.unpack candidate))) = Just 0
  | otherwise = case stated of
      Nothing -> Nothing
      Just size -> case ByteString.indexMaybe candidate (9 + size) of
        Nothing -> Nothing
        Just byte
          | byte == carriageReturn -> Just (10 + size)
          | Just place <- ByteString.elemIndex carriageReturn (ByteString.take longest candidate) ->
              Just (place + 1)
          | ByteString.length candidate >= longest -> Just 0
          | otherwise -> Nothing
  where
    header = [(== lineFeed), hex, hex, hex, hex, (== 0x30), hex, hex, hex]
    hex byte = isJust (hexValue byte)
    stated = case ByteString.unpack (ByteString.take 3 (ByteString.drop 6 candidate)) of
      [a, b, c] ->
        (\x y z -> fromIntegral x * 256 + fromIntegral y * 16 + fromIntegral z)
          <$> hexValue a
          <*> hexValue b
          <*> hexValue c
      _ -> Nothing
    -- Line feed, checksum, length field, 4095 counted characters, carriage return.
    longest = 10 + 0xFFF

lineFeed, carriageReturn :: Word8
lineFeed = 10
carriageReturn = 13
