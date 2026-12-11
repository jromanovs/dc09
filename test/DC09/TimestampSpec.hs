{-# LANGUAGE OverloadedStrings #-}

module DC09.TimestampSpec (spec) where

import DC09.Timestamp
  ( Window (..)
  , defaultWindow
  , formatTimestamp
  , onTime
  , parseTimestamp
  , toTimestamp
  )
import Data.Either (isLeft)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "timestamp" $ do
    it "TIM-01 writes _HH:MM:SS,MM-DD-YYYY in UTC" $
      formatTimestamp (toTimestamp noon) `shouldBe` "_12:34:56,02-28-2026"
    it "TIM-01 reads what it writes" $
      parseTimestamp "_12:34:56,02-28-2026" `shouldBe` Right (toTimestamp noon)
    it "TIM-01 refuses a date that does not exist with timestamp" $
      parseTimestamp "_12:34:56,02-30-2026" `shouldSatisfy` isLeft
    it "TIM-01 refuses a time that does not exist" $
      parseTimestamp "_24:00:00,02-28-2026" `shouldSatisfy` isLeft
  describe "window" $ do
    it "TIM-02 has the defaults 20 seconds ahead and 40 seconds behind" $
      defaultWindow `shouldBe` Window {ahead = 20, behind = 40}
    it "TIM-02 takes a frame at most 20 seconds ahead and at most 40 seconds behind" $
      fmap (onTime defaultWindow noon . toTimestamp . (`addUTCTime` noon)) [20, 21, -40, -41]
        `shouldBe` [True, False, True, False]
  where
    noon = UTCTime (fromGregorian 2026 2 28) (secondsToDiffTime 45296)
