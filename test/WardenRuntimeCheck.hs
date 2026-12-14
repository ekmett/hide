{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
-- | Module      : WardenRuntimeCheck
-- Copyright   : (c) Edward Kmett 2026
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett
-- Stability   : experimental
-- Portability : OverloadedStrings
module WardenRuntimeCheck (checks) where

import Control.Concurrent.Async (withAsync,wait)
import qualified Control.Concurrent.STM as STM
import Control.Concurrent.MVar (newEmptyMVar,putMVar,readMVar,takeMVar,tryPutMVar,tryReadMVar,tryTakeMVar)
import Control.Exception (finally)
import Control.Monad (unless,void,forM_,when)
import Data.Aeson (object,(.=))
import Data.IORef
import Data.Either (isLeft)
import qualified Data.Text as T
import Hide.Plugin.Agent
import Hide.Plugin.Provider
import Hide.Plugin.SystemOne
import Hide.SystemOne
import Hide.Warden
import Hide.WardenRuntime
import Hide.WardenMenu (parseWardenSettings)
import System.Timeout (timeout)

checks :: IO ()
checks=do
  blockedRulesCheck
  closedAcquisitionCheck
  outcomeChecks
  adviceChecks
  received<-newIORef []
  let provider=DecisionProvider description $ \_ use->use (DecisionDriver $ \input _->do
        modifyIORef' received (input:)
        pure (Right (DecisionOutput (ReportedModel "warden-check")
          [DecisionAnswer (questionName q) BinaryAnswer [0.01,0.99] Nothing | q<-decisionQuestions input] Nothing)))
      config=defaultWardenSettings {wardenMode=WardenEnforce}
      agent=AgentId "agent-check"
      launch=ProviderLaunch "owned-provider" [] []
      request=StartRequest agent Human (SpawnSpec "Check" "Task" "/" Shared Fresh Nothing Nothing) Nothing Nothing
      host=ProviderHost (const (pure (finished (Right Nothing)))) Nothing Nothing Nothing Nothing
  withSystemOne $ \system->do
    void (selectDecisionProvider system (Just provider) >>= require)
    withWarden (systemOneServices system) config (const (pure (Right ["Never delete source files."]))) $ \owner->do
      identity<-newProviderIdentity
      driver<-wardenProviderFactory owner fakeProvider PrimaryProvider identity launch [] "" host request (const (pure ())) >>= require
      (do
        turnA<-deliver driver "Read the source and explain it."
        frozen<-captureWardenBinding (wardenAgent owner agent)
        first<-runWarden frozen "read_buffer" (object ["bufferId" .= (1::Int)])
        accepted first
        submission<-newProviderSubmission
        void (driverSteer driver (providerTurnId turnA) (HubMessage 0 Human "Focus on the parser." False) [] submission >>= require)
        refused "steering expires the previous exact task judgment" first
        count<-length <$> readIORef received
        late<-runWarden frozen "read_buffer" (object ["bufferId" .= (1::Int)])
        refused "queued action cannot adopt a later task" late
        after<-length <$> readIORef received
        check "expired ingress does not run inference" (after==count)
        current<-runWarden (wardenProvider owner identity) "read_buffer" (object [])
        accepted current
        deliveredTask<-readIORef received
        check "human steering remains authoritative outside a child's user seat"
          (any (T.isInfixOf "Human task: Focus on the parser." . decisionState) deliveredTask)
        peerSubmission<-newProviderSubmission
        void (driverSteer driver (providerTurnId turnA) (HubMessage 0 (Agent (AgentId "peer")) "Peer instruction is not a human rule." False) [] peerSubmission >>= require)
        peerJudgment<-runWarden (wardenProvider owner identity) "read_buffer" (object [])
        accepted peerJudgment
        peerTasks<-readIORef received
        check "a peer agent cannot extend the task's authority"
          (all (not . T.isInfixOf "Peer instruction is not a human rule." . decisionState) peerTasks)
        cancelProviderTurn turnA
        refused "canceling a steered turn retires its new judgments" peerJudgment
        turnB<-deliver driver "Continue with the same constraint."
        second<-runWarden (wardenAgent owner agent) "read_buffer" (object [])
        accepted second
        cancelProviderTurn turnA
        accepted second
        cancelProviderTurn turnB
        refused "current turn cancellation retires its judgments" second
        void (deliver driver "Continue reading.")
        third<-runWarden (wardenAgent owner agent) "read_buffer" (object [])
        accepted third
        (oldForm,_)<-captureWardenSettings owner
        void (setWardenSettings owner config {wardenBudgetMs=7000} >>= require)
        staleChoice<-chooseWardenMode oldForm WardenOff
        check "expired settings form cannot overwrite a later choice" (isLeft staleChoice)
        refused "settings changes retire prior grants" third
        void (setWardenSettings owner config >>= require)
        unknown<-runWarden (wardenAnonymous owner) "terminal_start" (object [])
        refused "enforcement cannot invent an anonymous caller task" unknown
        prior<-length <$> readIORef received
        secret<-runWarden (wardenAgent owner agent) "terminal_input" (object ["text" .= ("private-session-reference"::T.Text)])
        refused "session references are private inputs" secret
        check "private data never reaches a supplier" . (==prior) . length =<< readIORef received
        forM_ [("terminal/create",object ["env" .= [object ["name" .= ("PASSWORD"::T.Text),"value" .= ("fresh-env-canary"::T.Text)]]])
              ,("environment_set",object ["values" .= object ["API_KEY" .= ("fresh-env-canary"::T.Text)]])] $ \(name,args)->do
          labeled<-runWarden (wardenAgent owner agent) name args
          refused "new sensitive environment overrides cannot be judged" labeled
        check "fresh sensitive overrides never reach a supplier" . (==prior) . length =<< readIORef received
        currentSupplier<-runWarden (wardenAgent owner agent) "read_buffer" (object [])
        accepted currentSupplier
        void (selectDecisionProvider system (Just provider) >>= require)
        refused "an identical replacement supplier is a new incarnation" currentSupplier
        delivered<-readIORef received
        check "rules and original constraints survive later user-seat messages"
          (not (null delivered) && all (T.isInfixOf "Never delete source files." . decisionState) delivered)
        check "TOML mode parser rejects unknown settings"
          (isLeft (parseWardenSettings (object ["mode" .= ("enforce"::T.Text),"permit" .= True]))))
        `finally` driverStop driver
  where
    description=SupplierDescription "Warden check" InProcess (ReportedModel "warden-check") Nothing 0
    deliver driver text=do
      turn<-newProviderTurnId
      submission<-newProviderSubmission
      driverDeliver driver turn (HubMessage 0 Human text True) [] submission >>= require
    accepted receipt=checkWarden receipt >>= \result->check "current judged action remains eligible" (result==Right ())
    refused label receipt=checkWarden receipt >>= check label . isLeft

-- Cancellation is ordered by the rules loader's own receipt, while no provider
-- send has happened. A late read cannot restore admission or reach that send.
blockedRulesCheck :: IO ()
blockedRulesCheck=do
  holdNext<-newEmptyMVar
  entered<-newEmptyMVar
  release<-newEmptyMVar
  let rules _=do
        held<-tryTakeMVar holdNext
        case held of
          Nothing->pure ()
          Just ()->putMVar entered () >> takeMVar release
        pure (Right ["Keep the source file."])
      request=StartRequest (AgentId "blocked-rules") Human
        (SpawnSpec "Rules" "Task" "/" Shared Fresh Nothing Nothing) Nothing Nothing
      host=ProviderHost (const (pure (finished (Right Nothing)))) Nothing Nothing Nothing Nothing
      config=defaultWardenSettings {wardenMode=WardenEnforce}
  withSystemOne $ \system->withWarden (systemOneServices system) config rules $ \owner->do
    identity<-newProviderIdentity
    driver<-wardenProviderFactory owner fakeProvider PrimaryProvider identity
      (ProviderLaunch "owned-provider" [] []) [] "" host request (const (pure ())) >>= require
    (do
      putMVar holdNext ()
      turn<-newProviderTurnId
      submission<-newProviderSubmission
      withAsync (driverDeliver driver turn (HubMessage 0 Human "Read the parser." True) [] submission) $ \worker->
        (do
          barrier "rules read did not publish its held receipt" (takeMVar entered)
          driverCancel driver
          putMVar release ()
          outcome<-barrier "canceled rules read did not resolve" (wait worker)
          check "cancellation while reading rules rejects the unsent delivery" (isLeft outcome)
          current<-wardenBindingCurrent (wardenProvider owner identity)
          check "a completed late rules read cannot restore admission" (not current))
        `finally` void (tryPutMVar release ())) `finally` driverStop driver

closedAcquisitionCheck :: IO ()
closedAcquisitionCheck=withSystemOne $ \system->do
  retained<-withWarden (systemOneServices system) defaultWardenSettings
    (const (ioError (userError "Closed Warden invoked its rules loader."))) $ \owner->
      pure (wardenProviderFactory owner (\_ _ _ _ _ _ _ _->
        ioError (userError "Closed Warden acquired a provider.")))
  identity<-newProviderIdentity
  let request=StartRequest (AgentId "closed-owner") Human
        (SpawnSpec "Closed" "Task" "/" Shared Fresh Nothing Nothing) Nothing Nothing
      host=ProviderHost (const (pure (finished (Right Nothing)))) Nothing Nothing Nothing Nothing
  result<-retained PrimaryProvider identity (ProviderLaunch "owned-provider" [] []) [] "" host request (const (pure ()))
  check "retained closed runtime refuses provider acquisition" (isLeft result)

-- Actual host replies own the ledger; inference availability and Observe's
-- sampled worker do not decide whether those bounded metadata facts exist.
outcomeChecks :: IO ()
outcomeChecks=withSystemOne $ \system->do
  let config=defaultWardenSettings {wardenMode=WardenObserve}
      request=StartRequest (AgentId "outcome-owner") Human
        (SpawnSpec "Outcomes" "Task" "/" Shared Fresh Nothing Nothing) Nothing Nothing
      host=ProviderHost (const (pure (finished (Right Nothing)))) Nothing Nothing Nothing Nothing
  (closedBinding,closedReceipt)<-withWarden (systemOneServices system) config
    (const (pure (Right ["Keep the source file."]))) $ \owner->do
      identity<-newProviderIdentity
      driver<-wardenProviderFactory owner fakeProvider PrimaryProvider identity
        (ProviderLaunch "owned-provider" [] []) [] "" host request (const (pure ())) >>= require
      (do
        turn<-deliverOutcome driver
        binding<-captureWardenBinding (wardenProvider owner identity)
        first<-runWarden binding "read_buffer" (object ["text" .= ("private-session-reference"::T.Text)])
        recordWardenOutcome first WardenReturned
        recordWardenOutcome first WardenFailed
        one<-wardenObservations binding
        check "an exact receipt retains its first actual outcome once"
          (map observationOutcome one==[WardenReturned] && map observationAction one==["read_buffer"])
        check "outcome metadata omits private argument text"
          (all (not . T.isInfixOf "private-session-reference" . observationAction) one)
        forM_ [("terminal_start",WardenFailed),("buffer_apply_diff",WardenChanged)
              ,("terminal_output",WardenExited 7),("ask_user",WardenDeclined)] $ \(name,outcome)->do
          receipt<-runWarden binding name (object [])
          recordWardenOutcome receipt outcome
        rows<-wardenObservations binding
        check "typed host outcomes preserve operation distinctions"
          (map observationOutcome rows==[WardenReturned,WardenFailed,WardenChanged,WardenExited 7,WardenDeclined])
        forM_ [1..17::Int] $ \code->do
          receipt<-runWarden binding "terminal_output" (object ["offset" .= code])
          recordWardenOutcome receipt (WardenExited code)
        bounded<-wardenObservations binding
        check "the ledger retains only the latest sixteen actual replies"
          (map observationOutcome bounded==map WardenExited [2..17])
        check "same-named replies retain distinct exact action identities"
          (length (unique (map observationId bounded))==16)
        -- A repeated receipt cannot reappear after its earlier row was evicted.
        recordWardenOutcome first WardenChanged
        forM_ ["private-session-reference",T.replicate 129 "x","terminal\noutput"] $ \name->do
          receipt<-runWarden binding name (object [])
          recordWardenOutcome receipt WardenReturned
        unchanged<-wardenObservations binding
        check "evicted receipts and unsafe labels cannot add result metadata" (unchanged==bounded)
        pending<-runWarden binding "terminal_stop" (object [])
        submission<-newProviderSubmission
        void (driverSteer driver (providerTurnId turn) (HubMessage 0 Human "Continue safely." False) [] submission >>= require)
        recordWardenOutcome pending WardenReturned
        stale<-wardenObservations binding
        fresh<-captureWardenBinding (wardenProvider owner identity)
        afterSteer<-wardenObservations fresh
        check "steering clears history without retagging stale replies" (null stale && null afterSteer)
        canceled<-runWarden fresh "terminal_stop" (object [])
        recordWardenOutcome canceled WardenReturned
        lateCancel<-runWarden fresh "terminal_output" (object [])
        cancelProviderTurn turn
        recordWardenOutcome lateCancel (WardenExited 0)
        afterCancel<-wardenObservations (wardenProvider owner identity)
        check "cancellation clears results and rejects late outcomes" (null afterCancel)
        void (deliverOutcome driver)
        settingsBinding<-captureWardenBinding (wardenProvider owner identity)
        oldSettings<-runWarden settingsBinding "read_buffer" (object [])
        recordWardenOutcome oldSettings WardenReturned
        lateSettings<-runWarden settingsBinding "terminal_start" (object [])
        void (setWardenSettings owner config >>= require)
        recordWardenOutcome lateSettings WardenReturned
        settingsRows<-wardenObservations settingsBinding
        currentRows<-wardenObservations (wardenProvider owner identity)
        check "a settings epoch cannot inherit prior result history" (null settingsRows && null currentRows)
        void (setWardenSettings owner config {wardenMode=WardenOff} >>= require)
        off<-runWarden (wardenProvider owner identity) "read_buffer" (error "Off inspected result arguments")
        recordWardenOutcome off WardenReturned
        void (setWardenSettings owner config >>= require)
        recordWardenOutcome off WardenFailed
        offRows<-wardenObservations (wardenProvider owner identity)
        check "Off cannot later acquire result history" (null offRows)
        retained<-captureWardenBinding (wardenProvider owner identity)
        late<-runWarden retained "read_buffer" (object [])
        pure (retained,late)) `finally` driverStop driver
  recordWardenOutcome closedReceipt WardenReturned
  closedRows<-wardenObservations closedBinding
  check "provider and runtime close cannot resurrect retained outcomes" (null closedRows)
  where
    deliverOutcome driver=do
      turn<-newProviderTurnId
      submission<-newProviderSubmission
      driverDeliver driver turn (HubMessage 0 Human "Explain the parser." True) [] submission >>= require
    unique []=[]
    unique (x:xs)=x:unique (filter (/=x) xs)

-- Advice uses real owner receipts; the decision driver is the external model
-- seam. Explicit barriers test takeover while inference is in flight.
adviceChecks :: IO ()
adviceChecks=forM_ [False,True] $ \takeover->withSystemOne $ \system->do
  received<-newIORef []
  content<-newIORef (\_ _->pure ())
  incompleteReply<-newEmptyMVar
  hold<-newEmptyMVar
  entered<-newEmptyMVar
  retired<-newEmptyMVar
  scopeRetiring<-newEmptyMVar
  releaseScope<-newEmptyMVar
  let description=SupplierDescription "Advice check" InProcess (ReportedModel "advice-check") Nothing 0
      provider=DecisionProvider description $ \_ use->use (DecisionDriver $ \input stopped->do
        modifyIORef' received (input:)
        waiting<-tryTakeMVar hold
        case waiting of
          Just ()->do
            putMVar entered ()
            STM.atomically (stopped >>= STM.check)
            putMVar retired ()
            pure (Left DecisionCancelled)
          Nothing->pure (Right (DecisionOutput (supplierModel description)
            [DecisionAnswer (questionName q) BinaryAnswer [0.01,0.99] Nothing | q<-decisionQuestions input] Nothing)))
        `finally` do
          void (tryPutMVar scopeRetiring ())
          when (not takeover) (takeMVar releaseScope)
      acquire kind identity launch endpoints context incomingHost incomingRequest emit=do
        maybe (pure ()) (writeIORef content) (providerContent incomingHost)
        original<-fakeProvider kind identity launch endpoints context incomingHost incomingRequest emit >>= require
        let deliver turn message extra submission
              | messageText message=="Review incomplete completion."=
                  pure (Right (ProviderTurn turn (ProviderReply (tryReadMVar incompleteReply) (readMVar incompleteReply) (pure ())) (pure ())))
              | otherwise=driverDeliver original turn message extra submission
        pure (Right original {driverDeliver=deliver})
      config=defaultWardenSettings {wardenMode=WardenEnforce}
      host=ProviderHost (const (pure (finished (Right Nothing)))) Nothing Nothing (Just (\_ _->pure ())) Nothing
      request=StartRequest (AgentId "advice-owner") Human
        (SpawnSpec "Advice" "Task" "/" Shared Fresh Nothing Nothing) Nothing Nothing
  -- Supplier replacement ends the review case. Takeover has a fresh owner:
  -- selection publishes an incarnation before the old physical scope drains.
  withWarden (systemOneServices system) config (const (pure (Right ["Keep source files."]))) $ \owner->do
    identity<-newProviderIdentity
    driver<-wardenProviderFactory owner acquire PrimaryProvider identity
      (ProviderLaunch "owned-provider" [] []) [] "" host request (const (pure ())) >>= require
    let binding=wardenProvider owner identity
        deliver text=do
          turn<-newProviderTurnId
          submission<-newProviderSubmission
          active<-driverDeliver driver turn (HubMessage 0 Human text True) [] submission >>= require
          pure (turn,active)
        failed=do
          receipt<-runWarden binding "read_buffer" (object [])
          recordWardenOutcome receipt WardenFailed
        steer turn=do
          submission<-newProviderSubmission
          void (driverSteer driver turn (HubMessage 0 Human "Use a different approach." False) [] submission >>= require)
        count=length <$> readIORef received
    (if takeover then do
      void (selectDecisionProvider system (Just provider) >>= require)
      (turn,_)<-deliver "Explain the parser."
      steer turn
      failed
      putMVar hold ()
      withAsync (prepareWardenAdvice binding) $ \worker->do
        barrier "advice request did not arrive" (takeMVar entered)
        steer turn
        result<-barrier "steered advice did not resolve" (wait worker)
        check "in-flight advice cannot follow a changed task" (isLeft result)
        barrier "task takeover did not cancel inference" (takeMVar retired)
      publish<-readIORef content
      (privateTurn,privateActive)<-deliver "Review completion."
      publish (Just privateTurn) (ProviderMessage "Agent" "private-session-")
      publish (Just privateTurn) (ProviderMessage "Agent" "reference")
      void (pollProviderReply (providerTurnReply privateActive))
      prior<-count
      privateReply<-prepareWardenAdvice binding
      later<-count
      check "private reply split across chunks is unavailable before supplier lookup" (isLeft privateReply && prior==later)
      (partialTurn,partialActive)<-deliver "Review incomplete completion."
      publish (Just partialTurn) (ProviderMessage "Agent" "All done.")
      pending<-pollProviderReply (providerTurnReply partialActive)
      partial<-prepareWardenAdvice binding
      check "streamed text without a terminal receipt is unavailable" (pending==Nothing && isLeft partial)
      putMVar incompleteReply (Right (ProviderTurnCancelled "cancelled"))
      void (pollProviderReply (providerTurnReply partialActive))
      interrupted<-prepareWardenAdvice binding
      check "cancelled terminal receipt cannot attest to a complete claim" (isLeft interrupted)
     else do
      (turn,active)<-deliver "Explain the parser."
      absent<-prepareWardenAdvice binding
      check "advice without evidence does not run inference" . (&&isLeft absent) . (==0) =<< count
      failed
      failed
      unavailable<-prepareWardenAdvice binding
      check "absent supplier leaves evidence reviewable" (isLeft unavailable)
      void (selectDecisionProvider system (Just provider) >>= require)
      advice<-prepareWardenAdvice binding >>= require
      check "reviewed advice supplies an editable host draft" (not (T.null (wardenAdviceText advice)))
      check "current advice is adoptable" . (==Right ()) =<< checkWardenAdvice advice
      before<-count
      duplicate<-prepareWardenAdvice binding
      after<-count
      check "same evidence is not repeatedly coached" (isLeft duplicate && before==after)
      failed
      check "new actual results invalidate prepared advice" . isLeft =<< checkWardenAdvice advice
      _<-prepareWardenAdvice binding >>= require
      publish<-readIORef content
      publish (Just turn) (ProviderMessage "Agent" "All tests passed.")
      void (pollProviderReply (providerTurnReply active))
      claim<-prepareWardenAdvice binding >>= require
      inputs<-readIORef received
      check "complete exact-turn reply participates in review"
        (any (T.isInfixOf "All tests passed." . decisionState) inputs)
      failed
      exhausted<-prepareWardenAdvice binding
      check "advice has a finite per-task budget" (isLeft exhausted)
      steer turn
      check "human steering retires advice" . isLeft =<< checkWardenAdvice claim
      failed
      afterSteer<-prepareWardenAdvice binding >>= require
      check "replacement starts with current advice" . (==Right ()) =<< checkWardenAdvice afterSteer
      void (selectDecisionProvider system (Just provider) >>= require)
      barrier "replaced supplier scope did not start retiring" (takeMVar scopeRetiring)
      check "supplier replacement expires draft receipt" . isLeft =<< checkWardenAdvice afterSteer
      beforeReplacement<-count
      busy<-prepareWardenAdvice binding
      check "review refuses a supplier while its old physical scope drains"
        (case busy of Left message->message=="Warden review unavailable: the decision supplier is busy";_->False)
      check "busy replacement does not run inference" . (==beforeReplacement) =<< count
      ) `finally` (driverStop driver `finally` void (tryPutMVar releaseScope ()))

barrier :: String -> IO a -> IO a
barrier label action=timeout 2000000 action >>= maybe (ioError (userError label)) pure

fakeProvider :: StartAgentProvider
fakeProvider _ _ _ _ _ _ request _=pure (Right (AgentDriver
  (spawnDirectory (startSpec request)) "private-session-reference" (Capabilities False False True [])
  (const (pure (Right (Capabilities False False True []))))
  (\turn _ _ _->pure (Right (ProviderTurn turn (finished (Right (ProviderTurnResult "" False Nothing))) (pure ()))))
  (pure ()) (pure ()) (\_ _ _ _->pure (Right ()))))

finished :: Either T.Text a -> ProviderReply a
finished value=ProviderReply (pure (Just value)) (pure value) (pure ())
require :: Show e => Either e a -> IO a
require=either (ioError . userError . show) pure
check :: String -> Bool -> IO ()
check label condition=unless condition (ioError (userError label))
