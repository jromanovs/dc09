{-# LANGUAGE OverloadedStrings #-}

module DC09.ReportSpec (spec) where

import DC09.Check (Case (..), Context (..), Exchange (..), Plan (..), Verdict (..))
import DC09.Frame (decode, makeHexNumber, wrap)
import DC09.Generators (noon)
import DC09.Receiver (defaultSettings, receive)
import DC09.Report
  ( Colour (..)
  , ColourChoice (..)
  , Format (..)
  , allowsColour
  , answerRecord
  , caseRecord
  , checkHeader
  , checkSummary
  , chooseColour
  , decodedRecord
  , heardRecord
  , listeningRecord
  , probeRecord
  , problemRecord
  , render
  , resultRecord
  , sentRecord
  )
import DC09.Transport (Protocol (..))
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = do
  describe "text of a frame"
    $ it
      "CLI-06 control characters of a frame are written as \\xHH, so a frame cannot move the cursor or start a line"
    $ do
      let decoded = decode (const []) (wrap "\"X\"0010L0#1234[\ESC[2J\nFAKE LINE\DEL]")
          text = mconcat (render (Plain NoColour) (decodedRecord Nothing decoded))
      (Text.any (`elem` ['\ESC', '\n', '\DEL']) text, "\\x1B[2J\\x0AFAKE LINE\\x7F" `Text.isInfixOf` text)
        `shouldBe` (False, True)
  describe "summary of check" $ do
    it "CLI-06 a count of zero has no colour" $
      take 1 (render (Plain AnsiColour) (checkSummary (take 1 results)))
        `shouldBe` ["\ESC[32mpassed 1\ESC[0m, failed 0, reported 0, not run 0"]
    it
      "CLI-04 after the counts names each failed case with its reason, the reported and the cases not run"
      $ render (Plain NoColour) (checkSummary results)
        `shouldBe` [ "passed 1, failed 1, reported 1, not run 2"
                   , "failed    CHK-08 wrong checksum: no answer expected, ACK 0008 received"
                   , "reported  CHK-13: not judged, as the standard sets no answer; "
                       <> "\"dc09 answers\" is what dc09 listen answers"
                   , "not run   CHK-10 128, CHK-20: each case says why; "
                       <> "keys are named with --key, the protocol with --protocol"
                   ]
    it
      "CLI-04 CLI-06 the JSON summary lists the failed cases with their reasons, the reported and the cases not run"
      $ fmap
        (\fragment -> fragment `Text.isInfixOf` mconcat (render Json (checkSummary results)))
        [ "\"failedCases\":[{\"case\":\"CHK-08\",\"reason\":\"no answer expected, ACK 0008 received\"}]"
        , "\"reportedCases\":[\"CHK-13\"]"
        , "\"notRunCases\":[\"CHK-10 128\",\"CHK-20\"]"
        , "\"failed\":1"
        ]
        `shouldBe` replicate 4 True
    it "CLI-04 prints only the counts when every case passed" $
      render (Plain NoColour) (checkSummary [(caseOf "CHK-01" True, Passed)])
        `shouldBe` ["passed 1, failed 0, reported 0, not run 0"]
    it "CLI-04 a reported case labels its answer as the answer of dc09, a judged case as expected" $
      case makeHexNumber "1234" of
        Nothing -> expectationFailure "1234 is not an account"
        Just account' -> do
          let context = Context Tcp account' account' Nothing []
              labels judged' verdict' =
                fmap
                  (Text.strip . Text.take 14)
                  ( drop
                      1
                      (render (Plain NoColour) (caseRecord context (caseOf "CHK-13" judged') [exchange] Nothing verdict'))
                  )
          (labels False (Reported "no answer"), labels True Passed)
            `shouldBe` (["sent", "dc09 answers", "received", "reported: no"], ["sent", "expected", "received", "passed"])
    it "CHK-11 prints the difference of the receiver's clock in text and JSON" $
      case makeHexNumber "1234" of
        Nothing -> expectationFailure "1234 is not an account"
        Just account' -> do
          let context = Context Tcp account' account' Nothing []
              record = caseRecord context (caseOf "CHK-11" True) [exchange] (Just 3.25) Passed
          ( filter ("clock" `Text.isInfixOf`) (render (Plain NoColour) record)
            , "\"clockDifferenceMs\":3250" `Text.isInfixOf` mconcat (render Json record)
            )
            `shouldBe` (["  clock         receiver ahead by 3250 ms"], True)
  describe "colour" $ do
    it "CLI-06 colours the verdicts: passed green, failed red, reported yellow, not run dim" $
      take 1 (render (Plain AnsiColour) (checkSummary results))
        `shouldBe` [ Text.intercalate
                       ", "
                       [ "\ESC[32mpassed 1\ESC[0m"
                       , "\ESC[31mfailed 1\ESC[0m"
                       , "\ESC[33mreported 1\ESC[0m"
                       , "\ESC[2mnot run 2\ESC[0m"
                       ]
                   ]
    it "CLI-06 colours the verdict of each case and the labels of the summary" $
      case makeHexNumber "1234" of
        Nothing -> expectationFailure "1234 is not an account"
        Just account' -> do
          let context = Context Tcp account' account' Nothing []
              verdictLine (case', verdict') = drop 1 (render (Plain AnsiColour) (caseRecord context case' [] Nothing verdict'))
          ( concatMap verdictLine results
            , fmap (Text.takeWhile (/= ' ')) (drop 1 (render (Plain AnsiColour) (checkSummary results)))
            )
            `shouldBe` (
                         [ "  \ESC[32mpassed\ESC[0m"
                         , "  \ESC[31mfailed\ESC[0m: no answer expected, ACK 0008 received"
                         , "  \ESC[33mreported\ESC[0m: ACK 0013"
                         , "  \ESC[2mnot run\ESC[0m: no key of 128 bits given"
                         , "  \ESC[2mnot run\ESC[0m: over UDP only"
                         ]
                       , ["\ESC[31mfailed\ESC[0m", "\ESC[33mreported\ESC[0m", "\ESC[2mnot"]
                       )
    it "CLI-06 colours the result of probe and of send" $
      ( render (Plain AnsiColour) (probeRecord True "ACK" 3)
      , render (Plain AnsiColour) (probeRecord False "none" 3)
      , render (Plain AnsiColour) (resultRecord True "ACK")
      , render (Plain AnsiColour) (resultRecord False "NAK")
      )
        `shouldBe` ( ["\ESC[32mOK\ESC[0m ACK 3 ms"]
                   , ["\ESC[31mFAIL\ESC[0m none 3 ms"]
                   , ["result \ESC[32macknowledged\ESC[0m: ACK"]
                   , ["result \ESC[31mfailed\ESC[0m: NAK"]
                   )
    it "CLI-06 JSON and text without colour carry no escape codes, from every kind of record" $
      case makeHexNumber "1234" of
        Nothing -> expectationFailure "1234 is not an account"
        Just account' -> do
          let context = Context Tcp account' account' Nothing []
              frame' = wrap "\"SIA-DCS\"0001L0#1234[#1234|NRP]"
              reception = receive defaultSettings noon (ByteString.replicate 16 0) frame'
              records =
                [ decodedRecord Nothing (decode (const []) frame')
                , decodedRecord Nothing (decode (const []) "not a frame")
                , listeningRecord 5000
                , heardRecord Udp "127.0.0.1:5001" Nothing reception
                , sentRecord [] 1 frame'
                , answerRecord [] (Just frame')
                , answerRecord [] Nothing
                , checkHeader "127.0.0.1:5000" context
                , checkSummary results
                , problemRecord "no connection"
                ]
                  <> [resultRecord succeeded "ACK" | succeeded <- [True, False]]
                  <> [probeRecord succeeded "ACK" 3 | succeeded <- [True, False]]
                  <> [ caseRecord context (caseOf "CHK-01" True) [exchange] (Just 1) verdict'
                     | verdict' <- [Passed, Failed "why", Reported "ACK", NotRunBecause "why"]
                     ]
              escaped =
                [ number
                | (number, record) <- zip [1 :: Int ..] records
                , format' <- [Json, Plain NoColour]
                , any (Text.isInfixOf "\ESC") (render format' record)
                ]
          escaped `shouldBe` []
    it "CLI-06 auto colours only where allowed; always and never do not ask" $
      [chooseColour choice allowed | choice <- [Auto, Always, Never], allowed <- [True, False]]
        `shouldBe` [AnsiColour, NoColour, AnsiColour, AnsiColour, NoColour, NoColour]
    it "CLI-06 colour is allowed on a terminal unless NO_COLOR is set and not empty" $
      [ allowsColour terminal variable | terminal <- [True, False], variable <- [Nothing, Just "", Just "1"]
      ]
        `shouldBe` [True, True, False, False, False, False]

results :: [(Case, Verdict)]
results =
  [ (caseOf "CHK-01" True, Passed)
  , (named "CHK-08" "wrong checksum", Failed "no answer expected, ACK 0008 received")
  , (caseOf "CHK-13" False, Reported "ACK 0013")
  , (caseOf "CHK-10 128" True, NotRunBecause "no key of 128 bits given")
  , (caseOf "CHK-20" False, NotRunBecause "over UDP only")
  ]
  where
    named identifier' title' = (caseOf identifier' True) {title = title'}

caseOf :: Text -> Bool -> Case
caseOf identifier' judged' = Case identifier' "a case" [] judged' (NotRun "")

exchange :: Exchange
exchange = Exchange "frame" Nothing Nothing (Right ())
