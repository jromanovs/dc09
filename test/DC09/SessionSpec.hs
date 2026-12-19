{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module DC09.SessionSpec (spec) where

import DC09.Frame (HexNumber, hexText)
import DC09.Generators (hexNumber, noon)
import DC09.Receiver (Forced (..), Mode (..))
import DC09.Session
  ( Choice (..)
  , Refused (..)
  , Rules (..)
  , Session (..)
  , SessionId (..)
  , Store
  , Table
  , candidates
  , claim
  , defaultRules
  , emptyTable
  , end
  , expireIn
  , forAccount
  , lookupIn
  , newStore
  , record
  , resultsAfter
  , sessionOf
  , setAnswer
  , start
  , startIn
  )
import Data.ByteString qualified as ByteString
import Data.List (unfoldr)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (Gen, choose, elements, forAll, vectorOf)

spec :: Spec
spec = describe "tests of the service" $ do
  it
    "SRV-02 reserves the PE's own account and refuses it to a second visitor until the first test ends"
    $ fmap fst (begin "b" "198.51.100.2" (Own ours) (opened "a" (Own ours) emptyTable))
      `shouldBe` Left (Busy (later (duration defaultRules)))
  it "SRV-02 never gives one account to two visitors at once, whatever the account" $
    forAll accounts $ \account' ->
      either
        busy
        (const False)
        (begin "b" "198.51.100.2" (Own account') (opened "a" (Own account') emptyTable))
  it "SRV-02 chooses a free account, not one in use and not one it chose within the quarantine" $ do
    let free = Free (fmap hexNumber ["7316", "5120", "0042"])
        two = opened "b" free (opened "a" (Own (hexNumber "7316")) emptyTable)
        ended = end noon (SessionId "b") two
        chosenAt time name offered =
          fmap
            (account . fst)
            ( start
                defaultRules
                time
                "198.51.100.3"
                (SessionId name)
                Nothing
                (Free (fmap hexNumber offered))
                ended
            )
    ( fmap account (sessionOf (SessionId "b") two)
      , chosenAt (later 60) "c" ["7316", "5120", "0042"]
      , chosenAt (later (quarantine defaultRules + 60)) "d" ["5120", "0042"]
      )
      `shouldBe` (Just (hexNumber "5120"), Right (hexNumber "0042"), Right (hexNumber "5120"))
  it "SRV-02 makes 20 candidates of four decimal digits from 40 random bytes" $
    forAll (ByteString.pack <$> vectorOf 40 (choose (0, 255))) $ \bytes ->
      let given = candidates bytes
       in length given == 20 && all (fourDigits . hexText) given
  it "SRV-03 ends a test at its time or when the visitor ends it, and its account is free again" $ do
    let one = opened "a" (Own ours) emptyTable
    ( isJust (forAccount (later 60) ours one)
      , isNothing (forAccount (later (duration defaultRules)) ours one)
      , isNothing (forAccount noon ours (end noon (SessionId "a") one))
      )
      `shouldBe` (True, True, True)
  it "SRV-03 deletes an ended test, its key and its results, without waiting for a new start" $ do
    store <- newStore :: IO (Store Text)
    _ <- startIn store defaultRules noon "198.51.100.1" (SessionId "a") Nothing (Own ours)
    expireIn store defaultRules (later (duration defaultRules))
    lookupIn store (sessionOf (SessionId "a")) >>= (`shouldSatisfy` isNothing)
  it "SRV-04 finds no test for an account that no visitor reserved" $
    forAccount noon ours (emptyTable :: Table Text) `shouldSatisfy` isNothing
  it "SRV-05 keeps the results of a test in order, at most as many as the rules say" $ do
    let rules = defaultRules {kept = 3}
        one =
          either
            (const emptyTable)
            snd
            (start rules noon "198.51.100.1" (SessionId "a") Nothing (Own ours) emptyTable)
        filled =
          foldl' (flip (record rules noon (SessionId "a"))) one ["1", "2", "3", "4", "5" :: Text]
    ( fmap (resultsAfter 0) (sessionOf (SessionId "a") filled)
      , fmap (resultsAfter 4) (sessionOf (SessionId "a") filled)
      )
      `shouldBe` (Just [(3, "3"), (4, "4"), (5, "5")], Just [(5, "5")])
  it
    "SRV-05 keeps a result only in the test it was answered for, not in a later test of the same account"
    $ do
      let first = opened "a" (Own ours) emptyTable
          second = opened "b" (Own ours) (end noon (SessionId "a") first)
          late = record defaultRules noon (SessionId "a") ("late" :: Text) second
      fmap (resultsAfter 0) (sessionOf (SessionId "b") late) `shouldBe` Just []
  it
    "SRV-07 refuses a test from an address that started as many as allowed within an hour, and allows it an hour later"
    $ do
      let rules = defaultRules {startsPerHour = 2}
          startAt clock name = start rules clock "198.51.100.1" (SessionId name) Nothing (Own ours)
          endedAt clock name = either (const emptyTable) (end clock (SessionId name) . snd)
          twice = endedAt noon "b" (startAt noon "b" (endedAt noon "a" (startAt noon "a" emptyTable)))
      ( either Just (const Nothing) (startAt (later 60) "c" twice)
        , either Just (const Nothing) (startAt (later 3601) "c" twice)
        )
        `shouldBe` (Just TooManyStarts, Nothing)
  it
    "SRV-12 forces the answers of one test for the count set, then answers by the rules, and leaves other tests alone"
    $ do
      let two = opened "b" (Own (hexNumber "5120")) (opened "a" (Own ours) emptyTable)
          set = fromMaybe two (setAnswer (SessionId "a") (Forcing ForcedNak (Just 2)) two)
          firstThree name = take 3 . unfoldr (Just . claim (SessionId name))
      (firstThree "a" set, firstThree "b" set, isNothing (setAnswer (SessionId "z") ByRules set))
        `shouldBe` ([Just ForcedNak, Just ForcedNak, Nothing], [Nothing, Nothing, Nothing], True)
  it "SRV-07 refuses a test over the limit of tests in all and of tests from one address" $ do
    let rules = defaultRules {tests = 2, perAddress = 1}
        startWith ::
          Text -> Text -> ByteString.ByteString -> Table Text -> Either Refused (Session Text, Table Text)
        startWith name address' number = start rules noon address' (SessionId name) Nothing (Own (hexNumber number))
        one = either (const emptyTable) snd (startWith "a" "198.51.100.1" "1111" emptyTable)
        two = either (const emptyTable) snd (startWith "c" "198.51.100.2" "2222" one)
    ( fmap fst (startWith "b" "198.51.100.1" "2222" one)
      , fmap fst (startWith "d" "198.51.100.3" "3333" two)
      )
      `shouldBe` (Left TooManyFromAddress, Left TooManyTests)
  where
    ours = hexNumber "1234"
    busy = \case
      Busy _ -> True
      _ -> False

-- | A test started at noon with the default rules.
begin :: Text -> Text -> Choice -> Table Text -> Either Refused (Session Text, Table Text)
begin name address' = start defaultRules noon address' (SessionId name) Nothing

-- | The table after a test that must start; the empty table when it did not.
opened :: Text -> Choice -> Table Text -> Table Text
opened name choice table = either (const emptyTable) snd (begin name "198.51.100.1" choice table)

later :: NominalDiffTime -> UTCTime
later seconds = addUTCTime seconds noon

fourDigits :: ByteString.ByteString -> Bool
fourDigits digits = ByteString.length digits == 4 && ByteString.all (\byte -> byte >= 48 && byte <= 57) digits

accounts :: Gen HexNumber
accounts = hexNumber . ByteString.pack <$> vectorOf 4 (elements [48 .. 57])
