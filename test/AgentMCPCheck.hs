-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : AgentMCPCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module AgentMCPCheck (checks) where

import AgentHubCheck (completedTurn)
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (unless,forM_)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Text as T
import System.Directory (getTemporaryDirectory, canonicalizePath)
import Hide.AgentHub
import qualified Hide.AgentUI
import Hide.AgentServicesHost (agentServices)
import Hide.Plugin.AgentServices (AgentServices(..))
import Hide.Plugin.Provider (ProviderTurnResult(..))
import qualified Hide.Plugin.Session as Plugin
import qualified Hide.Plugin.Tool as Tool

checks :: IO ()
checks=Tool.withTools [] [tool | Plugin.CoordinationTool tool<-Plugin.pluginTools Hide.AgentUI.plugin] $ \tools->do
  unless (not (Tool.hasTool tools "docs_read")) (error "Child coordination must not expose editor documentation tools")
  directory<-getTemporaryDirectory >>= canonicalizePath
  launched<-newIORef []
  configured<-newIORef []
  delivered<-newTVarIO []
  gate<-newTVarIO True
  let caps=Capabilities True True False [ConfigChoice "model-id" "model" "small" [("small","Small"),("large","Large")],ConfigChoice "effort-id" "thought_level" "low" [("low","Low"),("high","High")]]
      driver ident=AgentDriver directory ("private-test-key-"<>agentIdText ident) caps
        (\settings->modifyIORef' configured (++[settings]) >> pure (Right caps))
        (\turn message _ _->completedTurn turn $ do
          atomically (modifyTVar' delivered (++[message]))
          atomically (readTVar gate >>= check)
          pure (Right (ProviderTurnResult (messageText message) False (Just "finished"))))
        (atomically (writeTVar gate True)) (atomically (writeTVar gate True)) (\_ _ _ _->pure (Left "unsupported"))
      launcher request _=modifyIORef' launched (++[request]) >> pure (Right (driver (startAgent request)))
      right=either (error . T.unpack) pure
      isLeft (Left _)=True; isLeft _=False
      identOf value=case field "agent" value >>= field "id" of Just ident->AgentId ident; _->error "Missing public agent ID"
      ticketOf value=maybe (error "Missing message ticket") id (field "ticket" value::Maybe Int)
      target ident=object ["agentId" .= agentIdText ident]
  bracket (newAgentHub (HubLimits 5 2) launcher) closeAgentHub $ \hub->do
    owner<-registerAgent hub "Main" directory (driver (AgentId "primary")) >>= right
    let captured=agentServices hub (Agent owner) directory
        call actor name args=Tool.callTool tools (agentServices hub actor directory) name args
    outside<-serviceSpawn captured (SpawnSpec "Outside" "Work" (directory++"/elsewhere") Shared Fresh Nothing Nothing)
    ensure "captured services reject workspace substitution before provider startup" (isLeft outside)
    beforeServices<-readIORef launched
    ensure "rejected workspace acquires no provider" (null beforeServices)
    listing<-call (Agent owner) "agent_directory" (object []) >>= right
    ensure "directory exposes actual provider model/effort options" (all (`BS.isInfixOf` BL.toStrict (encode listing)) ["model-id","large","effort-id"])
    ensure "directory omits private provider keys" (not ("private-test-key" `BS.isInfixOf` BL.toStrict (encode listing)))
    spawned<-call (Agent owner) "agent_spawn" (object ["name" .= ("Child"::T.Text),"task" .= ("Initial work"::T.Text),
      "model" .= ("large"::T.Text),"effort" .= ("high"::T.Text),"workspace" .= object ["mode" .= ("worktree"::T.Text),"ref" .= ("HEAD"::T.Text),"branch" .= ("feature/child"::T.Text),"name" .= ("child feature"::T.Text)]]) >>= right
    let child=identOf spawned
    completed<-call (Agent owner) "agent_wait" (object ["agentId" .= agentIdText child,"ticket" .= ticketOf spawned,"timeoutMs" .= (1000::Int)]) >>= right
    ensure "spawn queues initial task and returns a waitable ticket" (field "status" completed==Just ("completed"::T.Text) && field "result" completed==Just (object ["text" .= ("Initial work"::T.Text),"truncated" .= False,"stopReason" .= ("finished"::T.Text)]))
    requests<-readIORef launched
    ensure "host actor and cwd alone determine ownership and workspace root" (case requests of
      [request]->startOwner request==Agent owner && spawnDirectory (startSpec request)==directory &&
        spawnWorkspace (startSpec request)==Worktree (Just "HEAD") (Just "feature/child") (Just "child feature")
      _->False)
    choices<-readIORef configured
    ensure "provider-owned model and effort IDs are configured" ([("model-id","large"),("effort-id","high")] `elem` choices)
    _<-call (Agent child) "agent_rename" (object ["agentId" .= agentIdText owner,"name" .= ("Human seat"::T.Text)]) >>= right
    sent<-call (Agent child) "agent_message" (object ["agentId" .= agentIdText owner,"text" .= ("Result for parent"::T.Text)]) >>= right
    _<-call (Agent child) "agent_wait" (object ["agentId" .= agentIdText owner,"ticket" .= ticketOf sent,"timeoutMs" .= (1000::Int)]) >>= right
    messages<-readTVarIO delivered
    ensure "child messages cannot impersonate the human seat" (any (\m->messageText m=="Result for parent" && messageAuthor m==Agent child && not (messageIsUserSeat m)) messages)
    denied<-call (Agent child) "agent_end" (target owner)
    ensure "child cannot end its ancestor" (isLeft denied)
    before<-length <$> readIORef launched
    forM_ [object ["name" .= ("Spoof"::T.Text),"task" .= ("task"::T.Text),"parentId" .= agentIdText owner],
           object ["name" .= ("Spoof"::T.Text),"task" .= ("task"::T.Text),"actor" .= ("human"::T.Text)],
           object ["name" .= ("Spoof"::T.Text),"task" .= ("task"::T.Text),"cwd" .= directory],
           object ["name" .= ("Spoof"::T.Text),"task" .= ("task"::T.Text),"workspace" .= object ["mode" .= ("shared"::T.Text),"cwd" .= directory]]]
      (\args->call (Agent child) "agent_spawn" args >>= ensure "identity/path spoofing arguments are rejected" . isLeft)
    after<-length <$> readIORef launched
    ensure "spoofed calls never launch a provider" (before==after)
    forked<-call (Agent child) "agent_spawn" (object ["name" .= ("Fork"::T.Text),"task" .= ("Fork task"::T.Text),"context" .= ("fork"::T.Text),"sourceAgentId" .= agentIdText child]) >>= right
    forkRequests<-readIORef launched
    ensure "fork source passes through trusted core validation" (case reverse forkRequests of request:_->startSource request==Just (PrivateSource child ("private-test-key-"<>agentIdText child)); _->False)
    ensure "omitted fork workspace retains isolated default" (case reverse forkRequests of request:_->spawnWorkspace (startSpec request)==Worktree Nothing Nothing Nothing; _->False)
    isolated<-call (Agent owner) "agent_spawn" (object ["name" .= ("Isolated default"::T.Text),"task" .= ("Independent work"::T.Text),"model" .= ("large"::T.Text),"effort" .= ("high"::T.Text)]) >>= right
    defaultRequests<-readIORef launched
    ensure "omitted workspace reaches hub as worktree while preserving model and effort" (case reverse defaultRequests of
      request:_->let selected=startSpec request in spawnWorkspace selected==Worktree Nothing Nothing Nothing && spawnContext selected==Fresh && spawnModel selected==Just "large" && spawnEffort selected==Just "high"
      _->False)
    _<-call (Agent owner) "agent_end" (target (identOf isolated)) >>= right
    shared<-call (Agent owner) "agent_spawn" (object ["name" .= ("Intentional shared"::T.Text),"task" .= ("Shared work"::T.Text),"workspace" .= object ["mode" .= ("shared"::T.Text)]]) >>= right
    sharedRequests<-readIORef launched
    ensure "explicit shared workspace reaches hub unchanged" (case reverse sharedRequests of request:_->spawnWorkspace (startSpec request)==Shared; _->False)
    _<-call (Agent owner) "agent_end" (target (identOf shared)) >>= right
    unsupported<-call Human "agent_spawn" (object ["name" .= ("Unknown model"::T.Text),"task" .= ("task"::T.Text),"model" .= ("invented"::T.Text)])
    ensure "unadvertised models return explicit failure" (isLeft unsupported)
    atomically (writeTVar gate False)
    pending<-call (Agent owner) "agent_message" (object ["agentId" .= agentIdText child,"text" .= ("Hold work"::T.Text)]) >>= right
    status<-call (Agent owner) "agent_wait" (object ["agentId" .= agentIdText child,"ticket" .= ticketOf pending,"timeoutMs" .= (0::Int)]) >>= right
    ensure "zero wait reports running without cancelling" (field "status" status==Just ("running"::T.Text))
    _<-call (Agent owner) "agent_cancel" (target child) >>= right
    cancelled<-call (Agent owner) "agent_wait" (object ["agentId" .= agentIdText child,"ticket" .= ticketOf pending,"timeoutMs" .= (1000::Int)]) >>= right
    ensure "cancel dispatch resolves the task ticket" (field "status" cancelled==Just ("cancelled"::T.Text))
    history<-call (Agent owner) "agent_history" (object ["agentId" .= agentIdText owner,"limit" .= (1::Int)]) >>= right
    ensure "history exposes bounded pagination" (field "hasMore" history==Just True && maybe False ((==1).length) (field "events" history::Maybe [Value]))
    typedHistory<-historyAgent hub (Agent owner) owner 0 1 >>= right
    ensure "MCP encodes the same public page as the typed service" (history==toJSON typedHistory)
    recordAgentEvent hub owner "wire-example" (String "Public detail")
    wireEvent<-call (Agent owner) "agent_search" (object ["agentId" .= agentIdText owner,"query" .= ("wire-example"::T.Text)]) >>= right
    ensure "MCP history preserves its public event envelope" (case field "events" wireEvent::Maybe [Value] of
      Just [event]->field "kind" event==Just ("wire-example"::T.Text) && field "author" event==Just (object ["kind" .= ("agent"::T.Text),"id" .= agentIdText owner]) &&
        field "detail" event==Just (String "Public detail") && field "index" event==(field "nextAfter" wireEvent::Maybe Int) &&
        field "hasMore" wireEvent==Just False && field "dropped" wireEvent==Just (0::Int)
      _->False)
    search<-call (Agent owner) "agent_search" (object ["agentId" .= agentIdText owner,"query" .= ("result for parent"::T.Text)]) >>= right
    ensure "search dispatch finds literal text ignoring case" ("Result for parent" `BS.isInfixOf` BL.toStrict (encode search))
    forM_ [("agent_directory",Null),("agent_directory",object ["parent" .= ("human"::T.Text)]),
      ("agent_spawn",object ["name" .= True,"task" .= ("x"::T.Text)]),
      ("agent_spawn",object ["name" .= ("x"::T.Text),"task" .= ("x"::T.Text),"model" .= Null]),
      ("agent_spawn",object ["name" .= ("x"::T.Text),"task" .= ("x"::T.Text),"context" .= ("fork"::T.Text)]),
      ("agent_wait",object ["agentId" .= agentIdText child,"ticket" .= (1::Int),"timeoutMs" .= (60001::Int)]),
      ("agent_history",object ["agentId" .= agentIdText child,"limit" .= (101::Int)]),
      ("agent_search",object ["agentId" .= agentIdText child,"query" .= (""::T.Text)]),
      ("agent_unknown",object [])] $ \(name,args)->call (Agent owner) name args >>= ensure "invalid types/ranges/unknown tools fail explicitly" . isLeft
    let childServices=agentServices hub (Agent child) directory
    _<-call (Agent owner) "agent_end" (target child) >>= right
    ended<-statusAgent hub Human (identOf forked) >>= right
    ensure "end dispatch terminates the descendant subtree" (field "status" ended==Just ("ended"::T.Text))
    inactive<-Tool.callTool tools childServices "agent_directory" (object [])
    ensure "ended authenticated callers lose authority" (isLeft inactive)
  ensure "all public tool schemas are strict objects with annotations" (length (Tool.toolDefinitions tools)==9 && all strict (Tool.toolDefinitions tools))
  putStrLn "Agent MCP checks passed"
  where
    strict value=case (field "inputSchema" value,field "annotations" value::Maybe Value) of
      (Just schema,Just _)->field "additionalProperties" schema==Just False
      _->False

field :: FromJSON a => Key -> Value -> Maybe a
field key=parseMaybe (withObject "field" (.:key))
ensure :: String -> Bool -> IO ()
ensure label ok=unless ok (error label)
