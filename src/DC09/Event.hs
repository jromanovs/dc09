{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | The data of an event (SPECIFICATION.md, section 8). The program has no
-- table of event names; a user may give one (PAY-03).
module DC09.Event
  ( Event (..)
  , Block (..)
  , ContactId (..)
  , Qualifier (..)
  , readEvent
  , Names
  , readNames
  , nameOf
  ) where

import DC09.Frame (Kind (..))
import DC09.Hex (isHexDigit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isAsciiLower, isDigit, isSpace, isUpper)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)

-- | The account of the data block, when it has one, and what follows it.
data Event
  = Sia (Maybe ByteString) [Block]
  | Cid (Maybe ByteString) ContactId
  | -- | Data of another protocol or of another form.
    Raw ByteString
  deriving (Eq, Show)

-- | One block of SIA-DCS data: the event code with the zone or user number
-- when present, or text of another form (PAY-01).
data Block = Code ByteString (Maybe ByteString) | Text ByteString
  deriving (Eq, Show)

-- | Qualifier, event code, group, zone or user (PAY-02).
data ContactId = ContactId Qualifier ByteString ByteString ByteString
  deriving (Eq, Show)

data Qualifier = New | Restore | Repeat
  deriving (Eq, Show)

-- | The event in the data block of a frame of this kind.
readEvent :: Kind -> ByteString -> Event
readEvent kind' data' = case kind' of
  SiaDcs -> Sia account' (concatMap blocks (Char8.split '/' (dropNew rest)))
  AdmCid -> maybe (Raw data') (Cid account') (contactId rest)
  _ -> Raw data'
  where
    (account', rest) = case Char8.break (== '|') data' of
      (marked, bar)
        | Just digits <- Char8.stripPrefix "#" marked
        , not (ByteString.null bar) ->
            (Just digits, ByteString.drop 1 bar)
      _ -> (Nothing, data')
    dropNew text = fromMaybe text (Char8.stripPrefix "N" text)

-- | The blocks of one part of the data between slashes. Modifiers, two
-- lower-case letters and a value such as @id7@ or @ti10:20:30@, may stand
-- before the event code without a slash, as in annex B.7 of the standard;
-- they give the same blocks as with one (PAY-01).
blocks :: ByteString -> [Block]
blocks text = case modifiers text of
  (found@(_ : _), rest)
    | Code {} <- block rest -> fmap Text found <> [block rest]
  _ -> [block text]

-- | The modifiers at the start of a part, and what follows them.
modifiers :: ByteString -> ([ByteString], ByteString)
modifiers text = case Char8.splitAt 2 text of
  (name, after)
    | ByteString.length name == 2
    , Char8.all isAsciiLower name
    , (value, rest) <- Char8.span isValue after
    , not (ByteString.null value) ->
        let (more, rest') = modifiers rest
         in (name <> value : more, rest')
  _ -> ([], text)
  where
    isValue c = isDigit c || c `elem` [':', '-', '.']

block :: ByteString -> Block
block text = case Char8.splitAt 2 text of
  (code, number)
    | ByteString.length code == 2 && Char8.all isUpper code && Char8.all isDigit number ->
        Code code (if ByteString.null number then Nothing else Just number)
  _ -> Text text

contactId :: ByteString -> Maybe ContactId
contactId text = case Char8.words text of
  [first, group, zone]
    | Just (q, code) <- Char8.uncons first
    , Just qualifier <- lookup q [('1', New), ('3', Restore), ('6', Repeat)]
    , all digits [(code, 3), (group, 2), (zone, 3)] ->
        Just (ContactId qualifier code group zone)
  _ -> Nothing
  where
    digits (field, size) = ByteString.length field == size && ByteString.all isHexDigit field

-- | Event names by code, read from a file a user gives.
newtype Names = Names (Map ByteString Text)
  deriving (Show)

-- | Lines of a code, spaces and a name; blank lines and lines that start
-- with @#@ are skipped. A line without a name is refused with its number.
readNames :: Text -> Either Text Names
readNames text = Names . Map.fromList <$> traverse entry (filter wanted (zip [1 :: Int ..] (Text.lines text)))
  where
    wanted (_, line) = not (Text.null (Text.strip line)) && not ("#" `Text.isPrefixOf` Text.stripStart line)
    entry (number, line) = case Text.break isSpace (Text.strip line) of
      (code, name)
        | not (Text.null (Text.strip name)) -> Right (encodeUtf8 code, Text.strip name)
      _ -> Left ("line " <> Text.pack (show number) <> ": a code and a name expected")

nameOf :: Names -> ByteString -> Maybe Text
nameOf (Names names) code = Map.lookup code names
