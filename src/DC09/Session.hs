{-# LANGUAGE StrictData #-}

-- | The tests of the service (SPECIFICATION.md, section 12): which visitor
-- holds which account, until when, and what the receiver made of the
-- frames of that account. Pure functions on a table; 'Store' keeps the
-- table in transactional memory, so that reserving an account is one step
-- that two visitors cannot both win (SRV-02).
module DC09.Session
  ( SessionId (..)
  , Rules (..)
  , defaultRules
  , Choice (..)
  , Refused (..)
  , Session (..)
  , Table
  , emptyTable
  , candidates
  , start
  , end
  , forAccount
  , sessionOf
  , record
  , resultsAfter
  , setAnswer
  , claim
  , Store
  , newStore
  , startIn
  , endIn
  , expireIn
  , lookupIn
  , recordIn
  , answerIn
  , claimIn
  ) where

import Control.Concurrent.STM
  ( TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , readTVarIO
  , writeTVar
  )
import DC09.Cipher (Key)
import DC09.Frame (HexNumber, makeHexNumber)
import DC09.Receiver (Forced, Mode (..), forcing)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)

-- | The random name of a test, kept by the visitor's browser.
newtype SessionId = SessionId Text
  deriving (Eq, Ord, Show)

-- | The limits of the service (SRV-02, SRV-03, SRV-05, SRV-07); each has
-- an option of @serve@ with this default.
data Rules = Rules
  { duration :: NominalDiffTime
  -- ^ How long a test holds its account.
  , quarantine :: NominalDiffTime
  -- ^ How long an account the service chose is not chosen again.
  , kept :: Int
  -- ^ Results kept for one test.
  , tests :: Int
  -- ^ Tests at once in all.
  , perAddress :: Int
  -- ^ Tests at once from one address.
  , startsPerHour :: Int
  -- ^ Tests one address may start within an hour.
  }
  deriving (Eq, Show)

-- | 30 minutes, 24 hours, 200 results, 1,000 tests, 3 from one address at
-- once, 10 started from one address within an hour.
defaultRules :: Rules
defaultRules =
  Rules
    { duration = 1800
    , quarantine = 86400
    , kept = 200
    , tests = 1000
    , perAddress = 3
    , startsPerHour = 10
    }

-- | The PE's own account, or one of these, chosen by the service.
data Choice = Own HexNumber | Free [HexNumber]
  deriving (Eq, Show)

data Refused
  = -- | The account is held by another test until then.
    Busy UTCTime
  | NoFreeAccount
  | TooManyTests
  | TooManyFromAddress
  | TooManyStarts
  deriving (Eq, Show)

-- | A test and the results of its frames, numbered from 1.
data Session a = Session
  { sessionId :: SessionId
  , account :: HexNumber
  , key :: Maybe (Key, Text)
  -- ^ The key and its hexadecimal digits, which only the visitor sees.
  , address :: Text
  -- ^ Where the visitor's browser is, for SRV-07.
  , ends :: UTCTime
  , results :: Seq (Int, a)
  , counted :: Int
  , answering :: Mode
  -- ^ How the test answers, set by its visitor (SRV-12).
  , forcedSoFar :: Int
  -- ^ Answers forced since the mode was set (RCV-14).
  }
  deriving (Eq, Show)

data Table a = Table
  { active :: Map HexNumber (Session a)
  , owners :: Map SessionId HexNumber
  , chosen :: Map HexNumber UTCTime
  -- ^ Accounts the service chose, and when their test ended.
  , started :: Map Text [UTCTime]
  -- ^ When each address started its tests within the last hour.
  }

emptyTable :: Table a
emptyTable = Table Map.empty Map.empty Map.empty Map.empty

-- | Accounts of four decimal digits, one from each two random bytes, so
-- that a PE that takes only Contact ID accounts can use them (SRV-02).
candidates :: ByteString -> [HexNumber]
candidates bytes = mapMaybe (makeHexNumber . fourDigits) (pairs (ByteString.unpack bytes))
  where
    pairs (high : low : rest) = (fromIntegral high * 256 + fromIntegral low) : pairs rest
    pairs _ = []
    fourDigits :: Int -> ByteString
    fourDigits number = ByteString.pack [48 + fromIntegral (number `div` place `mod` 10) | place <- [1000, 100, 10, 1]]

-- | Starts a test for the visitor at the address, unless a limit or a busy
-- account stands in the way (SRV-02, SRV-07).
start ::
  Rules ->
  UTCTime ->
  Text ->
  SessionId ->
  Maybe (Key, Text) ->
  Choice ->
  Table a ->
  Either Refused (Session a, Table a)
start rules now address' name key' choice table0
  | Map.size (active table) >= tests rules = Left TooManyTests
  | Map.size (Map.filter ((== address') . address) (active table)) >= perAddress rules =
      Left TooManyFromAddress
  | atLeast (startsPerHour rules) (Map.findWithDefault [] address' (started table)) =
      Left TooManyStarts
  | otherwise = case choice of
      Own account' -> case Map.lookup account' (active table) of
        Just holder -> Left (Busy (ends holder))
        Nothing -> Right (opened account' table)
      Free offered -> case find free offered of
        Just account' ->
          let (session, table') = opened account' table
           in Right (session, table' {chosen = Map.insert account' (ends session) (chosen table')})
        Nothing -> Left NoFreeAccount
  where
    table = expire rules now table0
    free account' =
      Map.notMember account' (active table)
        && maybe
          True
          (\ended -> diffUTCTime now ended >= quarantine rules)
          (Map.lookup account' (chosen table))
    opened account' t =
      let session = Session name account' key' address' (addUTCTime (duration rules) now) Seq.empty 0 ByRules 0
       in ( session
          , t
              { active = Map.insert account' session (active t)
              , owners = Map.insert name account' (owners t)
              , started = Map.insertWith (<>) address' [now] (started t)
              }
          )

-- | Whether the list holds at least this many items, without counting the rest.
atLeast :: Int -> [b] -> Bool
atLeast count items = count <= 0 || not (null (drop (count - 1) items))

-- | Ends the visitor's test now: its account, key and results are gone (SRV-03).
end :: UTCTime -> SessionId -> Table a -> Table a
end now name table = case Map.lookup name (owners table) of
  Nothing -> table
  Just account' ->
    table
      { active = Map.delete account' (active table)
      , owners = Map.delete name (owners table)
      , chosen = Map.adjust (const now) account' (chosen table)
      }

-- | Drops the tests whose time is over, and the chosen accounts whose
-- quarantine is over.
expire :: Rules -> UTCTime -> Table a -> Table a
expire rules now table =
  table
    { active = running
    , owners = Map.filter (`Map.member` running) (owners table)
    , chosen = Map.filter (\ended -> diffUTCTime now ended < quarantine rules) (chosen table)
    , started = Map.filter (not . null) (fmap (filter (\at -> diffUTCTime now at < 3600)) (started table))
    }
  where
    running = Map.filter ((> now) . ends) (active table)

-- | The running test that holds the account (SRV-04).
forAccount :: UTCTime -> HexNumber -> Table a -> Maybe (Session a)
forAccount now account' table = case Map.lookup account' (active table) of
  Just session | ends session > now -> Just session
  _ -> Nothing

-- | The visitor's test.
sessionOf :: SessionId -> Table a -> Maybe (Session a)
sessionOf name table = Map.lookup name (owners table) >>= (`Map.lookup` active table)

-- | Adds a result to the running test it was answered for, keeping the last
-- ones only (SRV-05). A test that ended meanwhile, and a later test of the
-- same account, get nothing (SRV-04).
record :: Rules -> UTCTime -> SessionId -> a -> Table a -> Table a
record rules now sessionId' result table = case sessionOf sessionId' table of
  Just session
    | ends session > now ->
        let number = counted session + 1
            added = session {results = keepLast (results session |> (number, result)), counted = number}
         in table {active = Map.insert (account session) added (active table)}
  _ -> table
  where
    keepLast items = Seq.drop (Seq.length items - kept rules) items

-- | Sets how the visitor's test answers and starts counting its forced
-- answers again (SRV-12); 'Nothing' without a test.
setAnswer :: SessionId -> Mode -> Table a -> Maybe (Table a)
setAnswer name mode table =
  ( \session ->
      table
        { active = Map.insert (account session) session {answering = mode, forcedSoFar = 0} (active table)
        }
  )
    <$> sessionOf name table

-- | The forced answer for the next frame of the test the rules answer, and
-- the table with it counted (RCV-14).
claim :: SessionId -> Table a -> (Maybe Forced, Table a)
claim name table = case sessionOf name table of
  Just session
    | Just chosen <- forcing (answering session) (forcedSoFar session) ->
        ( Just chosen
        , table
            { active = Map.insert (account session) session {forcedSoFar = forcedSoFar session + 1} (active table)
            }
        )
  _ -> (Nothing, table)

-- | The results numbered after the one given.
resultsAfter :: Int -> Session a -> [(Int, a)]
resultsAfter number = filter ((> number) . fst) . toList . results

-- | The table in transactional memory.
newtype Store a = Store (TVar (Table a))

newStore :: IO (Store a)
newStore = Store <$> newTVarIO emptyTable

startIn ::
  Store a ->
  Rules ->
  UTCTime ->
  Text ->
  SessionId ->
  Maybe (Key, Text) ->
  Choice ->
  IO (Either Refused (Session a))
startIn (Store variable) rules now address' name key' choice = atomically $ do
  table <- readTVar variable
  case start rules now address' name key' choice table of
    Left refused -> pure (Left refused)
    Right (session, table') -> writeTVar variable table' >> pure (Right session)

endIn :: Store a -> UTCTime -> SessionId -> IO ()
endIn (Store variable) now name = atomically (modifyTVar' variable (end now name))

-- | Deletes the tests that have ended by time, with their keys and results,
-- so that they do not wait in memory for the next start (SRV-03).
expireIn :: Store a -> Rules -> UTCTime -> IO ()
expireIn (Store variable) rules now = atomically (modifyTVar' variable (expire rules now))

lookupIn :: Store a -> (Table a -> b) -> IO b
lookupIn (Store variable) look = look <$> readTVarIO variable

answerIn :: Store a -> SessionId -> Mode -> IO Bool
answerIn (Store variable) name mode = atomically $ do
  table <- readTVar variable
  case setAnswer name mode table of
    Nothing -> pure False
    Just table' -> writeTVar variable table' >> pure True

claimIn :: Store a -> SessionId -> IO (Maybe Forced)
claimIn (Store variable) name = atomically $ do
  (chosen, table') <- claim name <$> readTVar variable
  writeTVar variable table'
  pure chosen

recordIn :: Store a -> Rules -> UTCTime -> SessionId -> a -> IO ()
recordIn (Store variable) rules now sessionId' result = atomically (modifyTVar' variable (record rules now sessionId' result))
