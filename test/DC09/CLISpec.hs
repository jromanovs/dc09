module DC09.CLISpec (spec) where

import DC09.CLI (programInfo)
import Data.Char (isDigit)
import Data.List (stripPrefix)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, renderFailure)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec =
  describe "command line" $ do
    it "CLI-09 prints the program name and version with --version and exits with 0" $
      case execParserPure defaultPrefs programInfo ["--version"] of
        Failure failure -> do
          let (text, code) = renderFailure failure "dc09"
          code `shouldBe` ExitSuccess
          stripPrefix "dc09 " text `shouldSatisfy` maybe False isVersion
        Success _ -> expectationFailure "--version was parsed as a run"
        CompletionInvoked _ -> expectationFailure "--version started completion"
    it
      "CLI-03 --account-key of listen takes an account of 3 to 16 digits and a key name, and refuses anything else"
      $ fmap
        (\given -> parses ["listen", "15000", "--account-key", given])
        ["1234=panel", "1234=", "1234=a b", "12345678901234567=panel", "12=panel"]
        `shouldBe` [True, False, False, False, False]
  where
    parses arguments = case execParserPure defaultPrefs programInfo arguments of
      Success _ -> True
      _ -> False
    isVersion number = not (null number) && all (\c -> isDigit c || c == '.') number
