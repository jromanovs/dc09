{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Why a frame was not read: the field, its position and the reason
-- (SPECIFICATION.md, FRM-01). Every parser of a field reports through
-- 'within' and 'refuse', so a refusal always names the field.
module DC09.Refusal
  ( Field (..)
  , fieldName
  , Refusal (..)
  , describeRefusal
  , Parser
  , within
  , refuse
  , parseWith
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Megaparsec
  ( ErrorFancy (..)
  , ParseError (..)
  , ParseErrorBundle (..)
  , Parsec
  , ShowErrorComponent (..)
  , parseError
  , region
  , runParser
  )

-- | The parts of a frame, in their order on the wire, and the two steps
-- that are not a field: decryption and the choice of a key.
data Field
  = LineFeed
  | Checksum
  | Length
  | Token
  | Sequence
  | ReceiverNumber
  | Prefix
  | Account
  | DataBlock
  | ExtendedBlock
  | Timestamp
  | CarriageReturn
  | Decryption
  | Key
  deriving (Eq, Ord, Show)

-- | The name a refusal gives the field.
fieldName :: Field -> Text
fieldName = \case
  LineFeed -> "line feed"
  Checksum -> "checksum"
  Length -> "length"
  Token -> "token"
  Sequence -> "sequence"
  ReceiverNumber -> "receiver number"
  Prefix -> "prefix"
  Account -> "account"
  DataBlock -> "data block"
  ExtendedBlock -> "extended data block"
  Timestamp -> "timestamp"
  CarriageReturn -> "carriage return"
  Decryption -> "decryption"
  Key -> "key"

-- | The decoder's answer for a frame it cannot read. The position counts
-- bytes from the line feed, which is byte 0.
data Refusal = Refusal {field :: Field, position :: Int, reason :: Text}
  deriving (Eq, Show)

-- | One line for a person.
--
-- >>> :set -XOverloadedStrings
-- >>> describeRefusal (Refusal Sequence 12 "four decimal digits expected")
-- "sequence at byte 12: four decimal digits expected"
describeRefusal :: Refusal -> Text
describeRefusal refusal =
  fieldName (field refusal)
    <> " at byte "
    <> Text.pack (show (position refusal))
    <> ": "
    <> reason refusal

data Fault = Fault Field Text
  deriving (Eq, Ord, Show)

instance ShowErrorComponent Fault where
  showErrorComponent (Fault part why) = Text.unpack (fieldName part <> ": " <> why)

type Parser = Parsec Fault ByteString

-- | Any failure inside the parser becomes a refusal of this field, at the
-- position where the parser stopped; a refusal already named inside is kept.
within :: Field -> Text -> Parser a -> Parser a
within part expected = region rename
  where
    rename (TrivialError offset _ _) = FancyError offset (Set.singleton (ErrorCustom (Fault part expected)))
    rename named = named

-- | Refuses the field at the given position.
refuse :: Field -> Int -> Text -> Parser a
refuse part offset why = parseError (FancyError offset (Set.singleton (ErrorCustom (Fault part why))))

-- | Runs a parser over the whole input. Positions are counted from @base@;
-- a failure no field claimed is given to @fallback@.
parseWith :: Field -> Int -> Parser a -> ByteString -> Either Refusal a
parseWith fallback base parser input = case runParser parser "" input of
  Right value -> Right value
  Left bundle -> let (first :| _) = bundleErrors bundle in Left (toRefusal first)
  where
    toRefusal (FancyError offset faults) =
      case [Refusal part (base + offset) why | ErrorCustom (Fault part why) <- Set.toList faults] of
        (named : _) -> named
        [] -> Refusal fallback (base + offset) "unexpected input"
    toRefusal (TrivialError offset _ _) = Refusal fallback (base + offset) "unexpected input"
