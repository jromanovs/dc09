{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TupleSections #-}

-- | The web part of the service (SPECIFICATION.md, section 12): the page,
-- and three requests of its script: the visitor's test, start and end.
-- A test is bound to its browser by a cookie (SRV-08); every answer
-- carries a policy without inline script and is never cached (SRV-09).
-- The clock and the random bytes come from the caller, so that the
-- requests can be tested without a network or a real clock.
module DC09.Web (Web (..), application, runWeb) where

import Control.Monad (guard)
import DC09.Cipher (keyLength, makeKey)
import DC09.Frame (HexNumber, hexText, makeHexNumber)
import DC09.Hex (encodeHex)
import DC09.Network (hostOf)
import DC09.Page (pageCss, pageHtml, pageJs)
import DC09.Receiver (Mode (..), allForced, forcedName, forcing)
import DC09.Session
  ( Choice (..)
  , Refused (..)
  , Rules (..)
  , Session
  , SessionId (..)
  , Store
  , answerIn
  , candidates
  , endIn
  , lookupIn
  , resultsAfter
  , sessionOf
  , startIn
  )
import DC09.Session qualified as Session
import Data.Aeson (Value, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isHexDigit)
import Data.Maybe (fromMaybe, isJust)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time (UTCTime)
import Network.HTTP.Types
  ( Status
  , status200
  , status400
  , status403
  , status404
  , status405
  , status409
  , status429
  , status503
  )
import Network.HTTP.Types.Header (Header, hCacheControl, hContentType, hCookie, hHost, hOrigin)
import Network.Wai (Application, Request (..), Response, getRequestBodyChunk, responseLBS)
import Network.Wai.Handler.Warp qualified as Warp

-- | What the web part needs from outside.
data Web = Web
  { store :: Store Value
  , rules :: Rules
  , now :: IO UTCTime
  , random :: Int -> IO ByteString
  , receiverPort :: Int
  -- ^ The DC-09 port, shown to the visitor.
  , behindProxy :: Bool
  -- ^ Whether only a proxy reaches the page (SRV-11).
  }

-- | The page and its requests.
application :: Web -> Application
application web request' respond' = do
  answer <- route web request'
  respond' answer

route :: Web -> Request -> IO Response
route web request' = case (requestMethod request', pathInfo request') of
  ("GET", []) -> pure (file "text/html; charset=utf-8" pageHtml)
  ("GET", ["app.css"]) -> pure (file "text/css; charset=utf-8" pageCss)
  ("GET", ["app.js"]) -> pure (file "text/javascript; charset=utf-8" pageJs)
  ("GET", ["test"]) -> do
    clock <- now web
    found <- visitorTest web request'
    pure (json status200 (state web clock (resultsFrom request') found) [])
  ("POST", ["test"]) -> sameOrigin request' (starting web request')
  ("POST", ["test", "end"]) ->
    sameOrigin request' $ do
      clock <- now web
      traverse_' (endIn (store web) clock) (cookieOf request')
      pure (json status200 (state web clock 0 Nothing) [("Set-Cookie", clearCookie)])
  ("POST", ["test", "answer"]) -> sameOrigin request' (answering web request')
  (_, path)
    | path `elem` [[], ["app.css"], ["app.js"], ["test"], ["test", "end"], ["test", "answer"]] ->
        pure (json status405 (problem "badRequest") [])
  _ -> pure (json status404 (problem "notFound") [])
  where
    traverse_' = maybe (pure ())

-- | Starts a test for the browser and sets its cookie (SRV-02, SRV-06, SRV-08).
-- A browser that holds a running test gets that test back, so that it
-- cannot leave a test it can no longer end.
starting :: Web -> Request -> IO Response
starting web request' = do
  clock <- now web
  held <- (>>= runningAt clock) <$> visitorTest web request'
  body <- limitedBody 1024 request'
  case (held, body >>= parseStart) of
    (Just session, _) -> pure (json status200 (state web clock 0 (Just session)) [])
    (Nothing, Nothing) -> pure (json status400 (problem "badRequest") [])
    (Nothing, Just (Left ())) -> pure (json status400 (problem "badAccount") [])
    (Nothing, Just (Right (choice, bits))) -> do
      name <- SessionId . decodeLatin1 . encodeHex <$> random web 16
      key' <- newKey bits
      offered <- case choice of
        Nothing -> Free . candidates <$> random web 40
        Just account' -> pure (Own account')
      started <- startIn (store web) (rules web) clock (visitorAddress web request') name key' offered
      pure $ case started of
        Right session -> json status200 (state web clock 0 (Just session)) [("Set-Cookie", cookie (rules web) name)]
        Left (Busy until') -> json status409 (object ["problem" .= ("busy" :: Text), "until" .= until']) []
        Left NoFreeAccount -> json status409 (problem "noFreeAccount") []
        Left TooManyFromAddress -> json status429 (problem "tooManyFromAddress") []
        Left TooManyStarts -> json status429 (problem "tooManyStarts") []
        Left TooManyTests -> json status503 (problem "tooManyTests") []
  where
    newKey bits
      | bits == 0 = pure Nothing
      | otherwise = do
          bytes <- random web (bits `div` 8)
          pure ((,decodeLatin1 (encodeHex bytes)) <$> makeKey bytes)

-- | Sets how the browser's test answers (SRV-12): a forced answer and how
-- many frames it is for, or the rules' answers when the answer is null.
answering :: Web -> Request -> IO Response
answering web request' = do
  body <- limitedBody 256 request'
  clock <- now web
  case (body >>= parseAnswer, cookieOf request') of
    (Nothing, _) -> pure (json status400 (problem "badRequest") [])
    (Just mode, Just name) -> do
      set <- answerIn (store web) name mode
      found <- if set then lookupIn (store web) (sessionOf name) else pure Nothing
      pure (json status200 (state web clock 0 found) [])
    (Just _, Nothing) -> pure (json status200 (state web clock 0 Nothing) [])

-- | The answer asked for, by its word, and the number of frames, null for
-- all; a null answer is the rules' answers.
parseAnswer :: Lazy.ByteString -> Maybe Mode
parseAnswer body = do
  value <- Aeson.decode body
  (word, count) <-
    parseMaybe (withObject "answer" (\o -> (,) <$> o .:? "answer" <*> o .:? "count")) value
  case word of
    Nothing -> pure ByRules
    Just given -> do
      chosen <- lookup given [(forcedName forced', forced') | forced' <- allForced]
      guard (all (\n -> n >= 1 && n <= 1000) count)
      pure (Forcing chosen count)

-- | The address a visitor's tests are counted by (SRV-07). Behind a
-- proxy every connection comes from the proxy, which writes the address it
-- was reached from last in @X-Forwarded-For@ (SRV-11); a visitor who sends
-- the header to a page reached directly does not choose their address.
visitorAddress :: Web -> Request -> Text
visitorAddress web request' = fromMaybe (hostOf (remoteHost request')) $ do
  guard (behindProxy web)
  forwarded <- lookup "X-Forwarded-For" (requestHeaders request')
  let address = Text.strip (Text.takeWhileEnd (/= ',') (decodeLatin1 forwarded))
  guard (not (Text.null address))
  pure address

-- | The account asked for (none: the service chooses one) and the length
-- of the key in bits; 'Left' for an account that is not 3 to 16
-- hexadecimal digits.
parseStart :: Lazy.ByteString -> Maybe (Either () (Maybe HexNumber, Int))
parseStart body = do
  value <- Aeson.decode body
  (given, bits) <-
    parseMaybe (withObject "start" (\o -> (,) <$> o .:? "account" <*> o .: "keyBits")) value
  guard (bits `elem` [0, 128, 192, 256 :: Int])
  pure $ case fmap Text.strip given of
    Nothing -> Right (Nothing, bits)
    Just "" -> Left ()
    Just digits
      | Text.compareLength digits 3 /= LT
          && Text.compareLength digits 16 /= GT
          && Text.all isHexDigit digits ->
          maybe
            (Left ())
            (\account' -> Right (Just account', bits))
            (makeHexNumber (encodeUtf8 (Text.toUpper digits)))
      | otherwise -> Left ()

-- | The test if it has not ended at this time.
runningAt :: UTCTime -> Session a -> Maybe (Session a)
runningAt clock session = if Session.ends session > clock then Just session else Nothing

-- | The state the script shows: the test of the browser, if any, with the
-- results after the number given.
state :: Web -> UTCTime -> Int -> Maybe (Session Value) -> Value
state web clock after found =
  object
    [ "minutes" .= (round (duration (rules web) / 60) :: Int)
    , "test" .= fmap test (runningAt clock =<< found)
    ]
  where
    test session =
      object
        [ "account" .= decodeLatin1 (hexText (Session.account session))
        , "ends" .= Session.ends session
        , "key" .= fmap snd (Session.key session)
        , "keyBits" .= fmap ((* 8) . keyLength . fst) (Session.key session)
        , "port" .= receiverPort web
        , "answer" .= answerWord (Session.answering session)
        , "answerCount" .= answerCount (Session.answering session)
        , "forcedLeft" .= forcedLeft session
        , "results" .= [withNumber number result | (number, result) <- resultsAfter after session]
        ]
    answerWord = \case
      ByRules -> Nothing
      Forcing chosen _ -> Just (forcedName chosen)
    answerCount = \case
      Forcing _ count -> count
      ByRules -> Nothing
    -- Whether the next frame the rules answer still takes the forced answer.
    forcedLeft session = isJust (forcing (Session.answering session) (Session.forcedSoFar session))
    withNumber number result = case result of
      Aeson.Object fields -> Aeson.Object (KeyMap.insert "number" (Aeson.toJSON number) fields)
      other -> other

-- | The browser's test, found by its cookie.
visitorTest :: Web -> Request -> IO (Maybe (Session Value))
visitorTest web request' = case cookieOf request' of
  Nothing -> pure Nothing
  Just name -> lookupIn (store web) (sessionOf name)

-- | The number after which the script wants results: @?after=N@.
resultsFrom :: Request -> Int
resultsFrom request' = case lookup "after" (queryString request') of
  Just (Just digits) | Just (number, rest) <- Char8.readInt digits, ByteString.null rest, number >= 0 -> number
  _ -> 0

cookieName :: ByteString
cookieName = "__Host-dc09"

-- | The cookie of a test: 128 random bits, sent back over HTTPS only, not
-- readable by scripts, not sent by other sites (SRV-08).
cookie :: Rules -> SessionId -> ByteString
cookie rules' (SessionId name) =
  cookieName
    <> "="
    <> encodeUtf8 name
    <> "; Path=/; Max-Age="
    <> encodeUtf8 (Text.pack (show (round (duration rules') :: Int)))
    <> "; Secure; HttpOnly; SameSite=Strict"

clearCookie :: ByteString
clearCookie = cookieName <> "=; Path=/; Max-Age=0; Secure; HttpOnly; SameSite=Strict"

cookieOf :: Request -> Maybe SessionId
cookieOf request' = do
  header <- lookup hCookie (requestHeaders request')
  let pairs = fmap (ByteString.break (== 61) . Char8.strip) (Char8.split ';' header)
  value <- lookup cookieName pairs
  let digits = ByteString.drop 1 value
  if ByteString.length digits == 32 && Char8.all isHexDigit digits
    then Just (SessionId (decodeLatin1 digits))
    else Nothing

-- | Runs the action only for a request from the page itself (SRV-08).
sameOrigin :: Request -> IO Response -> IO Response
sameOrigin request' action = case (lookup hOrigin headers, lookup hHost headers) of
  (Just origin, Just host)
    | origin `elem` ["http://" <> host, "https://" <> host] -> action
  _ -> pure (json status403 (problem "badOrigin") [])
  where
    headers = requestHeaders request'

-- | At most the given number of bytes of the body, or 'Nothing' for more.
limitedBody :: Int -> Request -> IO (Maybe Lazy.ByteString)
limitedBody limit request' = go ByteString.empty
  where
    go kept = do
      chunk <- getRequestBodyChunk request'
      let kept' = kept <> chunk
      if
        | ByteString.null chunk -> pure (Just (Lazy.fromStrict kept))
        | ByteString.length kept' > limit -> pure Nothing
        | otherwise -> go kept'

problem :: Text -> Value
problem name = object ["problem" .= name]

json :: Status -> Value -> [Header] -> Response
json status value extra = responseLBS status (guarded "application/json" <> extra) (encode value)

file :: ByteString -> ByteString -> Response
file kind bytes = responseLBS status200 (guarded kind) (Lazy.fromStrict bytes)

-- | The headers of every answer (SRV-09).
guarded :: ByteString -> [Header]
guarded kind =
  [ (hContentType, kind)
  ,
    ( "Content-Security-Policy"
    , "default-src 'none'; script-src 'self'; style-src 'self'; connect-src 'self'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'"
    )
  , (hCacheControl, "no-store")
  , ("X-Content-Type-Options", "nosniff")
  , ("Referrer-Policy", "no-referrer")
  ]

-- | Serves the application on the address and port, and runs the action
-- once it listens.
runWeb :: String -> Int -> IO () -> Application -> IO ()
runWeb host port ready =
  Warp.runSettings
    ( Warp.setHost
        (fromString host)
        (Warp.setPort port (Warp.setBeforeMainLoop ready Warp.defaultSettings))
    )
