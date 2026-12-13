{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Keys from the macOS keychain or the environment (SPECIFICATION.md,
-- CLI-08; decision 0006). The only module that runs the @security@
-- command and reads the environment for keys.
module DC09.Keychain
  ( Keys (..)
  , KeyFault (..)
  , Platform (..)
  , Security (..)
  , keychainKeys
  , systemKeys
  ) where

import DC09.Cipher (Key, keyForms, parseKey)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isAlphaNum, toUpper)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Info (os)
import System.Process.Typed (proc, readProcess, runProcess)

-- | Where the program finds and stores keys by name.
data Keys = Keys
  { findKey :: Text -> IO (Either KeyFault Key)
  , storeKey :: Text -> IO (Either Text ())
  }

data KeyFault
  = -- | No key of this name; the message names both places to put one.
    Missing Text
  | -- | A key was found but is not in an accepted form; the message
    -- names the forms and never the value.
    Malformed Text
  deriving (Eq, Show)

data Platform = MacOS | OtherSystem

-- | The @security@ command: run with its output captured, or with the
-- terminal, so that it can prompt.
data Security = Security
  { capture :: [String] -> IO (ExitCode, ByteString)
  , prompt :: [String] -> IO ExitCode
  }

-- | Keys on this machine.
systemKeys :: Keys
systemKeys = keychainKeys platform security lookupEnv
  where
    platform = if os == "darwin" then MacOS else OtherSystem
    security =
      Security
        { -- What security says on standard error, such as that an item is
          -- not in the keychain, is left out: the missing key has its own
          -- message, which names both places.
          capture = fmap (\(code, output, _) -> (code, Lazy.toStrict output)) . readProcess . proc "security"
        , prompt = runProcess . proc "security"
        }

-- | Keys found in the keychain first, then in the environment variable
-- @DC09_KEY_<NAME>@; on systems other than macOS only in the variable.
keychainKeys :: Platform -> Security -> (String -> IO (Maybe String)) -> Keys
keychainKeys platform security environment = Keys find store
  where
    find name = do
      stored <- case platform of
        MacOS -> do
          (code, output) <-
            capture security ["find-generic-password", "-s", service, "-a", Text.unpack name, "-w"]
          -- security ends the key with one line feed; a text key may
          -- itself end in a space, so nothing else is removed.
          let text = decodeUtf8Lenient output
          pure (if code == ExitSuccess then Just (fromMaybe text (Text.stripSuffix "\n" text)) else Nothing)
        OtherSystem -> pure Nothing
      given <- maybe (fmap Text.pack <$> environment (variable name)) (pure . Just) stored
      pure $ case given of
        Nothing -> Left (Missing (missing name))
        Just text ->
          either
            (const (Left (Malformed (keyForms <> "; the key named " <> name <> " is not one"))))
            Right
            (parseKey text)
    store name = case platform of
      MacOS -> do
        -- -w last and without a value: security prompts for the key, so it
        -- never is an argument of a process.
        code <- prompt security ["add-generic-password", "-s", service, "-a", Text.unpack name, "-U", "-w"]
        pure (if code == ExitSuccess then Right () else Left ("security could not store the key " <> name))
      OtherSystem ->
        pure
          (Left ("the keychain is on macOS only; set the environment variable " <> Text.pack (variable name)))
    missing name =
      "no key "
        <> name
        <> ": store it with dc09 key set "
        <> name
        <> " (macOS keychain), or set the environment variable "
        <> Text.pack (variable name)

service :: String
service = "dc09"

-- | @DC09_KEY_@ and the name in upper case, other characters as @_@.
variable :: Text -> String
variable name = "DC09_KEY_" <> fmap (\c -> if isAlphaNum c then toUpper c else '_') (Text.unpack name)
