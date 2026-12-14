{-# LANGUAGE OverloadedStrings #-}
-- SPDX-FileCopyrightText: 2026 Edward Kmett
-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0

module Main (main) where

import Control.Exception (finally)
import Control.Monad (unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import ExampleProvider (startExampleProvider)
import Hide.Plugin.Agent
import Hide.Plugin.Provider

main :: IO ()
main = do
  identity <- newProviderIdentity
  turn <- newProviderTurnId
  submission <- newProviderSubmission
  content <- newIORef []
  replay <- newIORef []
  let spec = SpawnSpec "Primary" "Conversation" "." Shared Fresh Nothing Nothing
      request = StartRequest (AgentId "example") Human spec Nothing Nothing
      message = HubMessage 1 Human "Hello!" True
      launch = ProviderLaunch "in-process-example" [] []
      denyPermission _ = pure (ProviderReply (pure (Just (Right Nothing))) (pure (Right Nothing)) (pure ()))
      host = ProviderHost denyPermission Nothing Nothing
        (Just (\ident update -> modifyIORef' content ((ident, update) :)))
        (Just (\batch -> modifyIORef' replay (batch :)))
      expected = "Hello from an in-process Haskell provider."
  driver <- require =<< startExampleProvider PrimaryProvider identity launch [] "" host request (const (pure ()))
  flip finally (driverStop driver) $ do
    receipt <- require =<< driverDeliver driver turn message [] submission
    check "receipt keeps the host turn identity" (providerTurnId receipt == turn)
    published <- readIORef content
    check "content is published before the reply" (published == [(Just turn, ProviderMessage "Agent" expected)])
    let reply = providerTurnReply receipt
        result = Right (ProviderTurnResult expected False Nothing)
    cancelProviderTurn receipt
    check "poll retains the completed result" . (== Just result) =<< pollProviderReply reply
    check "await returns the same result" . (== result) =<< awaitProviderReply reply

    next <- newProviderTurnId
    check "a submission is used at most once" . rejected =<< driverDeliver driver next message [] submission
    retired <- newProviderSubmission
    retireProviderSubmission retired
    check "a retired submission is refused" . rejected =<< driverDeliver driver next message [] retired
    driverStop driver
    fresh <- newProviderSubmission
    check "a stopped driver refuses delivery" . rejected =<< driverDeliver driver next message [] fresh
    check "refused deliveries publish no content" . (== published) =<< readIORef content
  check "a fresh session has no history callback" . null =<< readIORef replay
  resumedIdentity <- newProviderIdentity
  loaded <- require =<< startExampleProvider PrimaryProvider resumedIdentity launch [] "" host
    request {startResume = Just (driverSessionKey driver)} (const (pure ()))
  flip finally (driverStop loaded) $ do
    history <- readIORef replay
    check "successful resume publishes its display-only history before returning" $
      case history of
        [ProviderReplay [ReplayedUser "Hello!", ReplayedAssistant reply] False] -> reply == expected
        _ -> False
    check "loading history does not publish live messages" . (== [(Just turn, ProviderMessage "Agent" expected)]) =<< readIORef content
  where
    rejected = either (const True) (const False)

require :: Either Text a -> IO a
require = either (fail . show) pure

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
