{-# LANGUAGE OverloadedStrings #-}

module DC09.EventSpec (spec) where

import DC09.Event
  ( Block (..)
  , ContactId (..)
  , Event (..)
  , Qualifier (..)
  , nameOf
  , readEvent
  , readNames
  )
import DC09.Frame (Kind (..))
import Data.Either (isLeft)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "SIA-DCS" $ do
    it "PAY-01 splits the data into the account and event blocks with code and zone or user" $
      readEvent SiaDcs "#1234|Nri1/BA01/FA/OP0012"
        `shouldBe` Sia (Just "1234") [Text "ri1", Code "BA" (Just "01"), Code "FA" Nothing, Code "OP" (Just "0012")]
    it "PAY-01 reads modifiers before the event code without a slash as with one" $
      fmap (readEvent SiaDcs) ["#1234|Nid7ri2BA015", "#1234|Nid7/ri2/BA015"]
        `shouldBe` replicate 2 (Sia (Just "1234") [Text "id7", Text "ri2", Code "BA" (Just "015")])
    it "PAY-01 reads a date and a time before the event code as modifiers" $
      readEvent SiaDcs "#1234|Nda01-02-26ti10:20:30YT000"
        `shouldBe` Sia (Just "1234") [Text "da01-02-26", Text "ti10:20:30", Code "YT" (Just "000")]
    it "PAY-01 keeps a block of another form as text" $
      fmap (readEvent SiaDcs) ["#1234|NBA01x", "#1234|Nid7xyz", "#1234|Nid7^User^BA015"]
        `shouldBe` [ Sia (Just "1234") [Text "BA01x"]
                   , Sia (Just "1234") [Text "id7xyz"]
                   , Sia (Just "1234") [Text "id7^User^BA015"]
                   ]
  describe "ADM-CID" $ do
    it "PAY-02 gives the qualifier, the event code, the group and the zone" $
      fmap (readEvent AdmCid) ["#1234|1602 00 000", "#1234|3130 01 015", "#1234|6401 02 003"]
        `shouldBe` [ Cid (Just "1234") (ContactId New "602" "00" "000")
                   , Cid (Just "1234") (ContactId Restore "130" "01" "015")
                   , Cid (Just "1234") (ContactId Repeat "401" "02" "003")
                   ]
    it "PAY-02 keeps data of another form as text" $
      readEvent AdmCid "#1234|9602 00 000" `shouldBe` Raw "#1234|9602 00 000"
  describe "names" $ do
    it "PAY-03 reads a file that maps event codes to names, and finds a name by its code" $
      fmap
        (\names -> (nameOf names "BA", nameOf names "602", nameOf names "XX"))
        (readNames "# comment\nBA Burglary alarm\n602  Periodic test report\n\n")
        `shouldBe` Right (Just "Burglary alarm", Just "Periodic test report", Nothing)
    it "PAY-03 refuses a line without a name, with its number" $
      readNames "BA Burglary\nFA\n" `shouldSatisfy` isLeft
