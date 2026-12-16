module DC09.CLISpec (spec) where

import DC09.CLI (colourFrom, programInfo)
import Data.Char (isDigit)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (stripPrefix)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, renderFailure)
import System.Exit (ExitCode (..))
import System.IO (stdout)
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
    it "CLI-06 colour depends on whether standard output is a terminal and on NO_COLOR" $ do
      asked <- newIORef []
      let ask terminal variable =
            colourFrom
              (\handle -> modifyIORef asked (<> [show handle]) >> pure terminal)
              (\name -> modifyIORef asked (<> [name]) >> pure variable)
      answers <-
        sequence
          [ask terminal variable | terminal <- [True, False], variable <- [Nothing, Just "", Just "1"]]
      names <- readIORef asked
      (answers, take 2 names)
        `shouldBe` ([True, True, False, False, False, False], [show stdout, "NO_COLOR"])
    it
      "SRV-01 serve takes the DC-09 port, the port and address of the page and an option for every limit"
      $ fmap
        parses
        [ ["serve", "5000"]
        ,
          [ "serve"
          , "5000"
          , "--web-port"
          , "8080"
          , "--web-host"
          , "0.0.0.0"
          , "--test-minutes"
          , "30"
          , "--quarantine-hours"
          , "24"
          , "--results"
          , "200"
          , "--tests"
          , "1000"
          , "--tests-per-address"
          , "3"
          , "--max-connections"
          , "1000"
          , "--max-connections-per-address"
          , "20"
          , "--idle-time"
          , "60"
          , "--connection-lifetime"
          , "600"
          ]
        , ["serve", "0"]
        , ["serve", "5000", "--test-minutes", "0"]
        , ["serve", "5000", "--tests-per-address", "x"]
        ]
        `shouldBe` [True, True, False, False, False]
    it "SRV-11 serve takes --behind-proxy, a switch without a value" $
      fmap parses [["serve", "5000", "--behind-proxy"], ["serve", "5000", "--behind-proxy", "yes"]]
        `shouldBe` [True, False]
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
