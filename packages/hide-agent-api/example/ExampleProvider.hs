{-# LANGUAGE OverloadedStrings #-}
-- SPDX-FileCopyrightText: 2026 Edward Kmett
-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0

module ExampleProvider (startExampleProvider) where

import Control.Concurrent.MVar (modifyMVar_, newMVar, withMVar)
import Control.Concurrent.STM (atomically)
import Data.Aeson (object, (.=))
import Data.Text (Text)
import Hide.Plugin.Agent
import Hide.Plugin.Provider

startExampleProvider :: StartAgentProvider
startExampleProvider kind _identity _launch _endpoints _context host request emit
  | Just saved <- startResume request
  , kind /= PrimaryProvider || saved /= sessionKey = pure (Left "This example session is unavailable.")
  | spawnContext spec /= Fresh = pure (Left "Fork is unavailable.")
  | otherwise = do
      case startResume request of
        Just _ -> mapM_ (\publish -> publish (ProviderReplay
          [ReplayedUser "Hello!", ReplayedAssistant replyText] False)) (providerReplay host)
        Nothing -> pure ()
      -- Stop takes the same gate and waits for any admitted callbacks to finish.
      open <- newMVar True
      let deliver turn _message _blocks submission = withMVar open $ \live ->
            if not live then pure (Left "Provider stopped.") else do
              -- This in-process provider has no transport queue. Claiming the
              -- submission is the point at which it accepts the prompt.
              admitted <- atomically (claimProviderSubmission submission)
              if not admitted then pure (Left "Submission expired.") else do
                emit (ProviderUpdate "output" (object ["text" .= replyText, "truncated" .= False]))
                mapM_ (\content -> content (Just turn) (ProviderMessage "Agent" replyText))
                  (providerContent host)
                let result = Right (ProviderTurnResult replyText False Nothing)
                    reply = ProviderReply (pure (Just result)) (pure result) (pure ())
                pure (Right (ProviderTurn turn reply (pure ())))
      pure (Right AgentDriver
        { driverDirectory = spawnDirectory spec
        , driverSessionKey = sessionKey
        , driverCapabilities = capabilities
        , driverConfigure = \choices -> pure $ case choices of
            [] -> Right capabilities
            _ -> Left "Configuration is unavailable."
        , driverDeliver = deliver
        , driverCancel = pure ()
        , driverStop = modifyMVar_ open (const (pure False))
        , driverSteer = \_turn _message _blocks _submission -> pure (Left "Steering is unavailable.")
        })
  where
    spec = startSpec request
    capabilities = Capabilities False (kind == PrimaryProvider) False []
    sessionKey = "example-session"
    replyText :: Text
    replyText = "Hello from an in-process Haskell provider."
