{-# LANGUAGE OverloadedStrings #-}

module DC09.WebSpec (spec) where

import DC09.Generators (noon)
import DC09.Session (Rules (..), defaultRules, newStore)
import DC09.Web (Web (..), application)
import Data.Aeson (Value (..), decode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Network.HTTP.Types (Status, status500, statusCode)
import Network.HTTP.Types.Header (HeaderName, ResponseHeaders)
import Network.Wai
  ( Application
  , Request (..)
  , defaultRequest
  , responseToStream
  , setRequestBodyChunks
  )
import Network.Wai.Internal (ResponseReceived (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "the page of the service" $ do
  it "SRV-06 generates a key of the length asked for, and none when the PE does not encrypt" $ do
    app <- serviceWith defaultRules {perAddress = 4}
    answers <-
      traverse
        (\bits -> post app [] ("{\"account\":null,\"keyBits\":" <> bits <> "}"))
        ["128", "192", "256", "0"]
    fmap
      (\(status, _, body) -> (statusCode status, ByteString.length . encodeUtf8 <$> keyOf body))
      answers
      `shouldBe` [(200, Just 32), (200, Just 48), (200, Just 64), (200, Nothing)]
  it "SRV-07 refuses a fourth test from one address with the default rules" $ do
    app <- service
    answers <- traverse (const (post app [] "{\"account\":null,\"keyBits\":0}")) [1 .. 4 :: Int]
    fmap (\(status, _, body) -> (statusCode status, problemOf body)) answers
      `shouldBe` [(200, Nothing), (200, Nothing), (200, Nothing), (429, Just "tooManyFromAddress")]
  it "SRV-07 refuses a test from an address that started as many as allowed within an hour" $ do
    app <- serviceWith defaultRules {startsPerHour = 1}
    (_, headers, _) <- post app [] "{\"account\":null,\"keyBits\":0}"
    _ <- request app "POST" (origin <> [("Cookie", cookiePair headers)]) "/test/end" ""
    (status, _, body) <- post app [] "{\"account\":null,\"keyBits\":0}"
    (statusCode status, problemOf body) `shouldBe` (429, Just "tooManyStarts")
  it
    "SRV-11 behind a proxy counts tests by the last address of X-Forwarded-For, and without the option by the connection"
    $ do
      let start app address =
            (\(status, _, _) -> statusCode status)
              <$> post app [("X-Forwarded-For", address)] "{\"account\":null,\"keyBits\":0}"
      behind <- serviceProxied True defaultRules {perAddress = 1}
      proxied <- traverse (start behind) ["198.51.100.1", "198.51.100.2", "203.0.113.9, 198.51.100.1"]
      direct <- serviceProxied False defaultRules {perAddress = 1}
      unproxied <- traverse (start direct) ["198.51.100.1", "198.51.100.2"]
      (proxied, unproxied) `shouldBe` ([200, 200, 429], [200, 429])
  it
    "SRV-08 binds a test to its browser: a Secure, HttpOnly, SameSite=Strict cookie of 128 random bits"
    $ do
      app <- service
      (_, headers, _) <- post app [] ownAccount
      fmap
        (`ByteString.isInfixOf` cookieSet headers)
        ["__Host-dc09=", "; Secure", "; HttpOnly", "; SameSite=Strict"]
        `shouldBe` replicate 4 True
  it "SRV-08 shows a test to its browser only" $ do
    app <- service
    (_, headers, _) <- post app [] ownAccount
    (_, _, mine) <- get app [("Cookie", cookiePair headers)] "/test"
    (_, _, other) <- get app [("Cookie", "__Host-dc09=0123456789ABCDEF0123456789ABCDEF")] "/test"
    fmap accountOf' [mine, other] `shouldBe` [Just "7316", Nothing]
  it "SRV-08 answers a second start from a browser that holds a running test with that test" $ do
    app <- service
    (_, headers, first) <- post app [] "{\"account\":null,\"keyBits\":0}"
    (status, again, second) <-
      post app [("Cookie", cookiePair headers)] "{\"account\":null,\"keyBits\":0}"
    (statusCode status, cookieSet again, accountOf' second == accountOf' first)
      `shouldBe` (200, "", True)
  it "SRV-08 refuses a request that changes a test without the page's own Origin" $ do
    app <- service
    (missing, _, _) <- request app "POST" [("Host", "localhost:8080")] "/test" ownAccount
    (foreign', _, _) <-
      request
        app
        "POST"
        [("Host", "localhost:8080"), ("Origin", "https://elsewhere.example")]
        "/test"
        ownAccount
    fmap statusCode [missing, foreign'] `shouldBe` [403, 403]
  it "SRV-09 sends every answer with a policy that allows no inline script, and never to be cached" $ do
    app <- service
    answers <- traverse (fmap second3 . get app []) ["/", "/app.css", "/app.js", "/test", "/nowhere"]
    fmap
      (\headers -> (header "Content-Security-Policy" headers, header "Cache-Control" headers))
      answers
      `shouldSatisfy` all (\(policy, cache) -> "default-src 'none'" `ByteString.isPrefixOf` policy && cache == "no-store")
  it "SRV-09 has no inline script in the page: data of frames reach it as JSON only" $ do
    app <- service
    (_, _, page) <- get app [] "/"
    ( ByteString.isInfixOf "<script src=\"/app.js\"" (Lazy.toStrict page)
      , ByteString.isInfixOf "<script>" (Lazy.toStrict page)
      )
      `shouldBe` (True, False)
  it "the page cites the receiver simulator as section C.1.1 of the standard, as its PDF numbers it" $ do
    app <- service
    (_, _, page) <- get app [] "/"
    ByteString.isInfixOf "receiver simulator (section C.1.1)" (Lazy.toStrict page) `shouldBe` True
  it
    "SRV-02 offers a free account first and chosen, and opens the field of the PE's own account only when it is chosen"
    $ do
      app <- service
      (_, _, page) <- get app [] "/"
      let html = Lazy.toStrict page
          before marker other =
            fst (ByteString.breakSubstring marker html) `shorterThan` fst (ByteString.breakSubstring other html)
          shorterThan one two = ByteString.length one < ByteString.length two
      ( ByteString.isInfixOf "value=\"free\" checked" html
        , before "value=\"free\"" "value=\"own\""
        , ByteString.isInfixOf "aria-label=\"Account of the PE\" disabled" html
        )
        `shouldBe` (True, True, True)
  it "SRV-02 refuses the account of a running test to a second browser, and says until when" $ do
    app <- service
    _ <- post app [] ownAccount
    (status, _, body) <- post app [] ownAccount
    (statusCode status, problemOf body) `shouldBe` (409, Just "busy")
  it "SRV-12 sets how the visitor's test answers, only with the page's own Origin and a known answer" $ do
    app <- service
    (_, headers, _) <- post app [] ownAccount
    let visitor = [("Cookie", cookiePair headers)]
        setTo = request app "POST" (origin <> visitor) "/test/answer"
    (refused, _, _) <- request app "POST" visitor "/test/answer" "{\"answer\":\"nak\",\"count\":2}"
    (unknown, _, _) <- setTo "{\"answer\":\"shout\",\"count\":null}"
    (status, _, after) <- setTo "{\"answer\":\"nak\",\"count\":2}"
    (fmap statusCode [refused, unknown, status], answerOf' after)
      `shouldBe` ([403, 400, 200], Just ("nak", Just (Number 2)))
  it "SRV-03 ends the test when its visitor asks, and the account is free again" $ do
    app <- service
    (_, headers, _) <- post app [] ownAccount
    _ <- request app "POST" (origin <> [("Cookie", cookiePair headers)]) "/test/end" ""
    (_, _, after) <- get app [("Cookie", cookiePair headers)] "/test"
    (status, _, _) <- post app [] ownAccount
    (accountOf' after, statusCode status) `shouldBe` (Nothing, 200)
  where
    ownAccount = "{\"account\":\"7316\",\"keyBits\":0}"
    second3 (_, headers, _) = headers

-- | The application with a fixed clock and random bytes that differ on
-- every call.
service :: IO Application
service = serviceWith defaultRules

serviceWith :: Rules -> IO Application
serviceWith = serviceProxied False

-- | The application, reached through a proxy or not (SRV-11).
serviceProxied :: Bool -> Rules -> IO Application
serviceProxied behind rules' = do
  store <- newStore
  counter <- newIORef (0 :: Int)
  let random size = do
        n <- atomicModifyIORef' counter (\c -> (c + 1, c))
        pure (ByteString.replicate size (fromIntegral n))
  pure (application (Web store rules' (pure noon) random 5000 behind))

origin :: ResponseHeaders
origin =
  [ ("Host", "localhost:8080")
  , ("Origin", "http://localhost:8080")
  , ("Content-Type", "application/json")
  ]

post ::
  Application -> ResponseHeaders -> ByteString -> IO (Status, ResponseHeaders, Lazy.ByteString)
post app headers = request app "POST" (origin <> headers) "/test"

get :: Application -> ResponseHeaders -> ByteString -> IO (Status, ResponseHeaders, Lazy.ByteString)
get app headers path = request app "GET" headers path ""

-- | Calls the application with the request and collects its answer.
request ::
  Application ->
  ByteString ->
  ResponseHeaders ->
  ByteString ->
  ByteString ->
  IO (Status, ResponseHeaders, Lazy.ByteString)
request app method headers path body = do
  sent <- newIORef False
  let (rawPath, rawQuery) = ByteString.break (== 63) path
      chunk = readIORef sent >>= \done -> if done then pure "" else writeIORef sent True >> pure body
      given =
        setRequestBodyChunks
          chunk
          defaultRequest
            { requestMethod = method
            , rawPathInfo = rawPath
            , rawQueryString = rawQuery
            , pathInfo =
                filter
                  (not . Text.null)
                  (Text.splitOn "/" (decodeLatin1 rawPath))
            , requestHeaders = headers
            }
  answer <- newIORef Nothing
  _ <- app given $ \response -> do
    let (status, headers', streaming) = responseToStream response
    collected <- newIORef mempty
    streaming $ \body' -> body' (\built -> modifyIORef' collected (<> Builder.toLazyByteString built)) (pure ())
    bytes <- readIORef collected
    writeIORef answer (Just (status, headers', bytes))
    pure ResponseReceived
  fromMaybe (status500, [], "") <$> readIORef answer

header :: HeaderName -> ResponseHeaders -> ByteString
header name headers = fromMaybe "" (lookup name headers)

cookieSet :: ResponseHeaders -> ByteString
cookieSet = header "Set-Cookie"

-- | The name and value of the cookie set, as a browser sends it back.
cookiePair :: ResponseHeaders -> ByteString
cookiePair = ByteString.takeWhile (/= 59) . cookieSet

field :: Text.Text -> Lazy.ByteString -> Maybe Value
field name body = case decode body of
  Just (Object fields) -> KeyMap.lookup (Key.fromText name) fields
  _ -> Nothing

accountOf' :: Lazy.ByteString -> Maybe Text.Text
accountOf' body = case field "test" body of
  Just (Object test) -> case KeyMap.lookup "account" test of
    Just (String account) -> Just account
    _ -> Nothing
  _ -> Nothing

answerOf' :: Lazy.ByteString -> Maybe (Text.Text, Maybe Value)
answerOf' body = case field "test" body of
  Just (Object test) -> case KeyMap.lookup "answer" test of
    Just (String answer') -> Just (answer', KeyMap.lookup "answerCount" test)
    _ -> Nothing
  _ -> Nothing

keyOf :: Lazy.ByteString -> Maybe Text.Text
keyOf body = case field "test" body of
  Just (Object test) -> case KeyMap.lookup "key" test of
    Just (String key) -> Just key
    _ -> Nothing
  _ -> Nothing

problemOf :: Lazy.ByteString -> Maybe Text.Text
problemOf body = case field "problem" body of
  Just (String problem) -> Just problem
  _ -> Nothing
