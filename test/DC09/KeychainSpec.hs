{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DC09.KeychainSpec (spec) where

import DC09.Keychain (KeyFault (..), Keys (..), Platform (..), Security (..), keychainKeys)
import Data.ByteString (ByteString)
import Data.Either (isRight)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "keys" $ do
  it "CLI-08 key set calls security with -w last and no value, so that security prompts for the key" $ do
    (security, calls) <- recording (ExitSuccess, "")
    stored <- storeKey (keychainKeys MacOS security noEnvironment) "panel"
    stored `shouldBe` Right ()
    calls' <- readIORef calls
    calls' `shouldBe` [["add-generic-password", "-s", "dc09", "-a", "panel", "-U", "-w"]]
  it "CLI-08 reads a key from the macOS keychain first" $ do
    (security, calls) <- recording (ExitSuccess, hexKey <> "\n")
    found <-
      findKey
        (keychainKeys MacOS security (environment [("DC09_KEY_PANEL", "text:0123456789abcdef")]))
        "panel"
    fmap show found `shouldBe` Right "key of 128 bits"
    readIORef calls >>= (`shouldBe` [["find-generic-password", "-s", "dc09", "-a", "panel", "-w"]])
  it "CLI-08 removes only the line feed security adds, so a text key keeps its spaces" $ do
    (security, _) <- recording (ExitSuccess, "text:0123456789abcd  \n")
    found <- findKey (keychainKeys MacOS security noEnvironment) "panel"
    fmap show found `shouldBe` Right "key of 128 bits"
  it "CLI-08 reads the environment variable when the keychain has no key, and on other systems" $ do
    (security, _) <- recording (ExitFailure 44, "")
    onMac <-
      findKey
        (keychainKeys MacOS security (environment [("DC09_KEY_PANEL", "text:0123456789abcdef")]))
        "panel"
    elsewhere <-
      findKey (keychainKeys OtherSystem security (environment [("DC09_KEY_PANEL", hexText)])) "panel"
    (onMac, elsewhere) `shouldSatisfy` \(a, b) -> isRight a && isRight b
  it "CLI-08 names both places when no key is found" $ do
    (security, _) <- recording (ExitFailure 44, "")
    found <- findKey (keychainKeys MacOS security noEnvironment) "panel"
    found `shouldSatisfy` \case
      Left (Missing message) -> "dc09 key set panel" `Text.isInfixOf` message && "DC09_KEY_PANEL" `Text.isInfixOf` message
      _ -> False
  it "CLI-08 on another system stores no key and names the environment variable" $ do
    (security, calls) <- recording (ExitSuccess, "")
    stored <- storeKey (keychainKeys OtherSystem security noEnvironment) "panel"
    stored `shouldSatisfy` either ("DC09_KEY_PANEL" `Text.isInfixOf`) (const False)
    readIORef calls >>= (`shouldBe` [])
  where
    hexKey = "000102030405060708090A0B0C0D0E0F" :: ByteString
    hexText = "000102030405060708090A0B0C0D0E0F"
    noEnvironment = environment []
    environment pairs name = pure (lookup name pairs)
    recording answer = do
      calls <- newIORef []
      let record arguments = modifyIORef calls (<> [arguments])
          security =
            Security
              { capture = \arguments -> record arguments >> pure answer
              , prompt = \arguments -> record arguments >> pure (fst answer)
              }
      pure (security, calls)
