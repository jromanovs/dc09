module DC09.CLISpec (spec) where

import DC09.CLI (programInfo)
import Data.Char (isDigit)
import Data.List (stripPrefix)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, renderFailure)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec =
  describe "command line" $
    it "CLI-09 prints the program name and version with --version and exits with 0" $
      case execParserPure defaultPrefs programInfo ["--version"] of
        Failure failure -> do
          let (text, code) = renderFailure failure "dc09"
          code `shouldBe` ExitSuccess
          stripPrefix "dc09 " text `shouldSatisfy` maybe False isVersion
        Success () -> expectationFailure "--version was parsed as a run"
        CompletionInvoked _ -> expectationFailure "--version started completion"
  where
    isVersion number = not (null number) && all (\c -> isDigit c || c == '.') number
