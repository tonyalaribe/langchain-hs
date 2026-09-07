{-# LANGUAGE OverloadedStrings #-}

module Test.Langchain.HTTP.OpenAI (tests) where

import qualified Data.ByteString.Lazy as BL
import Data.IORef
import GHC.Clock (getMonotonicTimeNSec)
import Langchain.HTTP.OpenAI (httpLbsWithRetry)
import Network.HTTP.Conduit
import Network.HTTP.Types
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Tasty
import Test.Tasty.HUnit

rateLimited :: BL.ByteString
rateLimited = "{\"error\":{\"code\":\"rate_limit_exceeded\"}}"

tests :: TestTree
tests =
  testGroup
    "OpenAI HTTP retries"
    [ testCase label $ do
        requests <- newIORef []
        let app request respond = do
              body <- strictRequestBody request
              n <- atomicModifyIORef' requests $ \seen -> (body : seen, length seen)
              let status = if n < failures then firstStatus else status200
              respond $ responseLBS status headers payload
        testWithApplication (pure app) $ \serverPort -> do
          manager <- newManager tlsManagerSettings
          request <- parseRequest $ "http://127.0.0.1:" ++ show serverPort ++ "/embeddings"
          started <- getMonotonicTimeNSec
          response <-
            httpLbsWithRetry request {method = "POST", requestBody = RequestBodyLBS "same input"} manager
          ended <- getMonotonicTimeNSec
          assertBool "respects the minimum retry delay" (fromIntegral (ended - started) / 1e9 >= minimumDelay)
          responseStatus response @?= expectedStatus
          responseBody response @?= payload
          seen <- readIORef requests
          seen @?= replicate expectedCalls "same input"
    | (label, failures, firstStatus, headers, payload, expectedStatus, expectedCalls, minimumDelay) <-
        [
          ( "retries temporary 429 with the same input"
          , 1
          , status429
          , [("Retry-After", "0")]
          , rateLimited
          , status200
          , 2
          , 0 :: Double
          )
        , ("stops after two retries", 99, status429, [("Retry-After", "0")], rateLimited, status429, 3, 0)
        ,
          ( "does not retry quota failures"
          , 1
          , status429
          , []
          , "{\"error\":{\"code\":\"insufficient_quota\"}}"
          , status429
          , 1
          , 0
          )
        , ("does not retry invalid input", 1, status400, [], rateLimited, status400, 1, 0)
        , ("does not retry unknown errors", 1, status429, [], "not JSON", status429, 1, 0)
        ,
          ( "defers a delay above its retry budget"
          , 1
          , status429
          , [("Retry-After", "31")]
          , rateLimited
          , status429
          , 1
          , 0
          )
        ,
          ( "honors fractional retry seconds"
          , 1
          , status429
          , [("Retry-After", "0.05")]
          , rateLimited
          , status200
          , 2
          , 0.05
          )
        ,
          ( "falls back when Retry-After is invalid"
          , 1
          , status429
          , [("Retry-After", "NaN")]
          , rateLimited
          , status200
          , 2
          , 1
          )
        , ("backs off without Retry-After", 1, status429, [], rateLimited, status200, 2, 1)
        ,
          ( "accepts an elapsed HTTP date"
          , 1
          , status429
          , [("Retry-After", "Sat, 01 Jan 2000 00:00:00 GMT")]
          , rateLimited
          , status200
          , 2
          , 0
          )
        ,
          ( "defers a future HTTP date"
          , 1
          , status429
          , [("Retry-After", "Sun, 01 Jan 2040 00:00:00 GMT")]
          , rateLimited
          , status429
          , 1
          , 0
          )
        ,
          ( "retries slow_down"
          , 1
          , status429
          , [("Retry-After", "0")]
          , "{\"error\":{\"code\":\"slow_down\"}}"
          , status200
          , 2
          , 0
          )
        ]
    ]
