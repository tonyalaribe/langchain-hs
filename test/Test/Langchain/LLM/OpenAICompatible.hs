{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.Langchain.LLM.OpenAICompatible (tests) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (cancel, race, wait, waitCatch, withAsync)
import Control.Monad (void)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Langchain.LLM.OpenAICompatible as LLM
import Network.HTTP.Types (status500)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import qualified OpenAI.V1.Chat.Completions as OAI
import qualified OpenAI.V1.Models as Models
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "OpenAI cancellation"
    [ testCase ("cancellation escapes " ++ label) $ do
        entered <- newEmptyMVar
        release <- newEmptyMVar
        let app _ respond = putMVar entered () >> takeMVar release >> respond (responseLBS status500 [] "unused")
            client port = LLM.OpenAICompatible "test" [] (Just $ "http://127.0.0.1:" ++ show port) "test"
        testWithApplication (pure app) $ \port ->
          withAsync (request $ client port) $ \worker -> do
            started <- race (takeMVar entered) (wait worker)
            case started of
              Left () -> pure ()
              Right early -> assertFailure $ "request ended before reaching local server: " ++ show early
            cancel worker
            result <- waitCatch worker
            putMVar release ()
            assertBool "cancellation must remain an exception, not a provider error" (isLeft result)
        testWithApplication (pure $ \_ respond -> respond $ responseLBS status500 [] "provider failure") $ \port -> do
          result <- request $ client port
          assertBool "synchronous provider failures remain in the error channel" (isLeft result)
    | (label, request) <-
        [ ("generate", \client -> void <$> LLM.generate client "test" (Just params))
        , ("chat", \client -> void <$> LLM.chat client (LLM.defaultMessage :| []) (Just params))
        ]
    ]
  where
    params :: OAI.CreateChatCompletion
    params = OAI._CreateChatCompletion {OAI.model = Models.Model "test"}
