{-# LANGUAGE OverloadedStrings #-}

module Langchain.HTTP.OpenAI (httpLbsWithRetry) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Data.Aeson (decode, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, getCurrentTime, parseTimeM)
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Conduit
import Network.HTTP.Types (statusCode)
import System.Random (randomRIO)
import Text.Read (readMaybe)

{- | Retry temporary OpenAI rate limits for replayable request bodies. At most
two retries may start within 30 seconds of the original request. Each request
retains the caller's response timeout. Exceptions (including cancellation)
propagate; terminal HTTP responses are returned unchanged.
-}
httpLbsWithRetry :: Request -> Manager -> IO (Response BL.ByteString)
httpLbsWithRetry request manager = do
  start <- getMonotonicTimeNSec
  let elapsed = do
        now <- getMonotonicTimeNSec
        pure (fromIntegral (now - start) / 1e9 :: Double)
      go retries = do
        response <- httpLbs request manager
        if retries >= (2 :: Int) || not (replayable $ requestBody request) || not (temporaryLimit response)
          then pure response
          else do
            now <- getCurrentTime
            jitter <- randomRIO (0, 0.25 :: Double)
            let delay = fromMaybe (2 ** fromIntegral retries) (retryAfter now response) + jitter
            spent <- elapsed
            if delay > 30 - spent
              then pure response
              else do
                threadDelay (ceiling $ delay * 1e6)
                afterWait <- elapsed
                if afterWait >= 30 then pure response else go (retries + 1)
  go 0

replayable :: RequestBody -> Bool
replayable (RequestBodyBS _) = True
replayable (RequestBodyLBS _) = True
replayable (RequestBodyBuilder _ _) = True
replayable _ = False

temporaryLimit :: Response BL.ByteString -> Bool
temporaryLimit response =
  statusCode (responseStatus response) == 429
    && maybe False (`elem` (["rate_limit_exceeded", "slow_down"] :: [Text])) code
  where
    code =
      decode (responseBody response)
        >>= parseMaybe
          ( withObject "response" $ \o ->
              o .: "error" >>= withObject "error" (.: "code")
          )

retryAfter :: UTCTime -> Response BL.ByteString -> Maybe Double
retryAfter now response = do
  value <- BS.unpack <$> lookup "Retry-After" (responseHeaders response)
  let seconds = do
        n <- readMaybe value
        if isNaN n || isInfinite n || n < 0 then Nothing else Just n
      date = do
        target <- parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" value
        pure $ max 0 (realToFrac $ diffUTCTime target now)
  seconds <|> date
