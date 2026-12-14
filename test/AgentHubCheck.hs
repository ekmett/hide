-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : AgentHubCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module AgentHubCheck (checks, completedTurn, emptyTurnResult, collectionChecks) where
import Control.Concurrent
import Control.Concurrent.Async (withAsync, cancel, wait, waitCatch)
import Control.Concurrent.STM
import Control.Exception (bracket, finally, evaluate, SomeAsyncException, fromException)
import Control.Monad (unless,void,forM_,when)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (isJust,isNothing)
import Data.Unique (newUnique,hashUnique)
import System.Mem (performGC)
import System.Mem.Weak (Weak,mkWeakPtr,deRefWeak)
import qualified Data.Text as T
import qualified Data.Vector as V
import System.Timeout (timeout)
import System.Directory (getTemporaryDirectory, canonicalizePath)
import System.FilePath ((</>))
import Hide.AgentHub
import Hide.Plugin.Provider

-- Exercise eviction without reading the history counter, which itself used to
-- discharge the chain that incorrectly retained already-discarded events.
collectionChecks :: IO ()
collectionChecks=do
  directory<-getTemporaryDirectory >>= canonicalizePath
  started<-newEmptyMVar
  release<-newEmptyMVar
  let launch request _=putMVar started (startAgent request) >> takeMVar release
      spec=SpawnSpec "Collection" "Collection check" directory Shared Fresh Nothing Nothing
  bracket (newAgentHub (HubLimits 1 0) launch) closeAgentHub $ \hub->
    -- Hold startup before installDriver creates a concurrent history reader.
    -- The provider lifetime ends with this check, including assertion failures.
    withAsync (spawnAgent hub Human spec) $ \_->do
      ident<-timeout 10000000 (takeMVar started) >>= maybe (error "Collection agent did not reserve its identity") pure
      weak<-recordCollectibleEvent hub ident
      performGC
      retained<-isJust <$> deRefWeak weak
      unless retained (error "Agent history did not retain its current event")
      forM_ [1..150::Int] $ \n->recordAgentEvent hub ident "event" (String (T.pack (show n)))
      captured<-agentConversationView hub Human ident Nothing >>= either (error . T.unpack) evaluate
      held<-newMVar captured
      forM_ [151..1100::Int] $ \n->recordAgentEvent hub ident "event" (String (T.pack (show n)))
      -- A sidebar read demands the current entry but not the evicted-event count.
      _<-agentSummaries hub >>= evaluate . length . show
      performGC
      gone<-isNothing <$> deRefWeak weak
      unless gone (error "Agent history or a held conversation tail retains evicted events")
      saved<-readMVar held
      unless (fmap length (agentViewRecentEvents saved)==Just 100)
        (error "A held conversation view lost its bounded tail")
      void (agentSummaries hub >>= evaluate . length)

{-# NOINLINE recordCollectibleEvent #-}
recordCollectibleEvent :: AgentHub -> AgentId -> IO (Weak Value)
recordCollectibleEvent hub ident=do
  serial<-hashUnique <$> newUnique
  value<-evaluate (String (T.pack (show serial)))
  weak<-mkWeakPtr value Nothing
  recordAgentEvent hub ident "event" value
  pure weak

checks :: IO ()
checks=do
  directory <- getTemporaryDirectory >>= canonicalizePath
  deliveries<-newTVarIO []
  stops<-newTVarIO (0::Int)
  gate<-newTVarIO True
  let caps=Capabilities True True False [ConfigChoice "model-id" "model" "small" [("small","Small"),("large","Large")],ConfigChoice "effort-id" "thought_level" "low" [("low","Low"),("high","High")],ConfigChoice "format-id" "output_format" "text" [("text","Text")]]
      driver ident=AgentDriver directory ("private-provider-key-"<>agentIdText ident) caps
        (\_->pure (Right caps))
        (\turn message _ _->completedTurn turn $ do atomically (modifyTVar' deliveries (++[(ident,message)])); atomically (readTVar gate >>= check); pure (Right (ProviderTurnResult (messageText message) False Nothing)))
        (atomically (writeTVar gate True))
        (atomically (modifyTVar' stops (+1) >> writeTVar gate True))
        (\_ _ _ _ ->pure (Left "Unsupported steering"))
      launch request emit=emit (ProviderUpdate "provider" (object ["connected" .= True])) >> pure (Right (driver (startAgent request)))
      spec name=SpawnSpec name "Test task" directory Shared Fresh Nothing Nothing
      ensure label value=unless value (error label)
      right=either (error.T.unpack) pure
      isLeft (Left _)=True; isLeft _=False
      field key value=parseMaybe (withObject "field" (.:key)) value
  bracket (newAgentHub (HubLimits 4 2) launch) closeAgentHub $ \hub->do
    initial <- listAgents hub Human >>= right
    ensure "empty directory reports its configured limits"
      (field "totalActiveLimit" initial == Just (4::Int) && field "directSubagentLimit" initial == Just (2::Int))
    root<-registerAgent hub "Main" directory (driver (AgentId "primary")) >>= right
    first<-spawnAgent hub (Agent root) (spec "Parser") >>= right
    second<-spawnAgent hub (Agent root) (spec "Renderer") >>= right
    denied<-spawnAgent hub (Agent root) (spec "One too many")
    ensure "direct child capacity is atomic" (isLeft denied)
    grandchild<-spawnAgent hub (Agent first) (spec "Lexer") >>= right
    deniedTotal<-spawnAgent hub Human (spec "No capacity")
    ensure "primary counts toward total" (isLeft deniedTotal)
    deniedParent<-endAgent hub (Agent grandchild) root
    ensure "child cannot end parent" (isLeft deniedParent)
    renamed<-renameAgent hub (Agent second) first "Parse source"
    ensure "agents can ascribe names to others" (renamed==Right ())
    selected<-agentSummary hub first >>= right
    summaries<-agentSummaries hub
    unknownSummary<-agentSummary hub (AgentId "missing")
    ensure "typed directory reads preserve exact identity, renamed label and ancestry"
      (summaryId selected==first && summaryName selected=="Parse source" && summaryParent selected==Just root &&
        any (\entry->summaryId entry==first && summaryName entry==summaryName selected) summaries && isLeft unknownSummary)
    duplicate<-renameAgent hub Human first " renderer "
    ensure "names are unique ignoring case and outer spaces" (isLeft duplicate)
    badName<-renameAgent hub Human first "bad\nname"
    ensure "names reject control characters" (isLeft badName)
    transcript<-historyAgent hub Human first 0 100 >>= right
    ensure "renames retain actor audit" ("agent-3" `BS.isInfixOf` BL.toStrict (encode transcript) && "previousName" `BS.isInfixOf` BL.toStrict (encode transcript))
    atomically (writeTVar gate False)
    ticket<-sendAgent hub (Agent first) root "Message to the human seat" >>= right
    pending<-waitAgent hub Human root ticket 1 >>= right
    ensure "bounded waits report running" (field "status" pending==Just ("running"::T.Text))
    atomically (writeTVar gate True)
    completed<-waitAgent hub Human root ticket 1000 >>= right
    ensure "prompt completion is waitable" (field "status" completed==Just ("completed"::T.Text))
    sent<-readTVarIO deliveries
    ensure "agent to primary never masquerades as human user" (case [m | (_,m)<-sent,messageText m=="Message to the human seat"] of [m]->messageAuthor m==Agent first && not (messageIsUserSeat m); _->False)
    ownerTicket<-sendAgent hub (Agent root) first "Owner prompt" >>= right
    _<-waitAgent hub Human first ownerTicket 1000 >>= right
    sentAgain<-readTVarIO deliveries
    ensure "parent owns child user seat" (any (\(_,m)->messageText m=="Owner prompt" && messageIsUserSeat m) sentAgain)
    ended<-endAgent hub (Agent root) first
    ensure "ancestor can end child and descendant" (ended==Right ())
    grandStatus<-statusAgent hub Human grandchild >>= right
    ensure "ending subtree closes descendants" (field "status" grandStatus==Just ("ended"::T.Text))
    blockedActor<-sendAgent hub (Agent first) second "cannot act after ending"
    ensure "ended caller loses authority" (isLeft blockedActor)
    unknownModel<-spawnAgent hub Human ((spec "Bad model") {spawnModel=Just "invented"})
    ensure "only provider-advertised model choices are accepted" (isLeft unknownModel)
    chosen<-spawnAgent hub Human ((spec "Chosen") {spawnModel=Just "large",spawnEffort=Just "high"}) >>= right
    forked<-spawnAgent hub (Agent chosen) ((spec "Fork") {spawnContext=Fork chosen}) >>= right
    listing<-listAgents hub Human >>= right
    ensure "directory does not reveal private provider keys" (not ("private-provider-key" `BS.isInfixOf` BL.toStrict (encode listing)))
    savedHistory<-historyAgent hub Human first 0 100 >>= right
    snap<-snapshotHub hub
    restored<-restoreHub (HubLimits 4 2) (\_ _->error "recovery must never start a process") snap >>= right
    restoredStatus<-statusAgent restored Human chosen >>= right
    beforeStatus<-statusAgent hub Human chosen >>= right
    ensure "checkpoint capabilities preserve provider-specific categories without an ACP adapter"
      ((field "capabilities" restoredStatus :: Maybe Value)==field "capabilities" beforeStatus)
    restoredHistory<-historyAgent restored Human first 0 100 >>= right
    ensure "checkpoint recovery preserves typed public events and cursors" (restoredHistory==savedHistory)
    recovered<-statusAgent restored Human forked >>= right
    ensure "recovery is inert but can describe resume availability" (field "status" recovered==Just ("recovered"::T.Text) && field "reconnectable" recovered==Just True)
    recoveredView<-agentConversationView restored Human forked Nothing >>= right
    recoveredTarget<-agentQueryTarget restored forked
    ensure "a recovered child cannot accept Query and advertises reconnect"
      (agentViewQueryBlock recoveredView==Just "Agent is disconnected." &&
        agentViewCanReconnect recoveredView && isLeft recoveredTarget)
    endedRecovered<-statusAgent restored Human first >>= right
    ensure "explicitly ended agents remain ended on restore" (field "status" endedRecovered==Just ("ended"::T.Text) && field "reconnectable" endedRecovered==Just False)
    closeAgentHub restored
    reconnectLimits<-newIORef (HubLimits 2 0)
    resumed<-restoreHubWithLimits (const (Right <$> readIORef reconnectLimits)) launch snap >>= right
    deniedDirect<-reconnectAgent resumed forked
    ensure "reconnect honors current direct-child limit" (isLeft deniedDirect)
    _<-reconnectAgent resumed chosen >>= right
    deniedExternal<-reconnectAgent resumed root
    ensure "child reconnect cannot claim the external primary" (isLeft deniedExternal)
    writeIORef reconnectLimits (HubLimits 1 2)
    deniedCapacity<-reconnectAgent resumed forked
    ensure "reconnect honors current total active limit" (isLeft deniedCapacity)
    writeIORef reconnectLimits (HubLimits 2 2)
    beforeReconnect<-readTVarIO deliveries
    _<-reconnectAgent resumed forked >>= right
    liveView<-agentConversationView resumed Human forked Nothing >>= right
    _<-agentQueryTarget resumed forked >>= right
    ensure "reconnecting restores Query availability"
      (isNothing (agentViewQueryBlock liveView) && not (agentViewCanReconnect liveView))
    ensure "reconnect does not replay saved task" . (==beforeReconnect) =<< readTVarIO deliveries
    duplicateReconnect<-reconnectAgent resumed forked
    ensure "active child cannot be loaded twice" (isLeft duplicateReconnect)
    closeAgentHub resumed
    reconnectStarted<-newEmptyMVar
    reconnectRelease<-newEmptyMVar
    let loading request _=putMVar reconnectStarted request >> readMVar reconnectRelease >> pure (Right (driver (startAgent request)))
    loadingHub<-restoreHub (HubLimits 1 2) loading snap >>= right
    withAsync (reconnectAgent loadingHub forked) $ \pendingReconnect->do
      request<-takeMVar reconnectStarted
      ensure "host reconnect supplies saved reference without fork source"
        (startResume request==Just ("private-provider-key-"<>agentIdText forked) && startSource request==Nothing)
      raced<-reconnectAgent loadingHub chosen
      ensure "pending reconnect atomically reserves capacity" (isLeft raced)
      _<-endAgent loadingHub Human forked >>= right
      putMVar reconnectRelease ()
      endedLoad<-wait pendingReconnect
      ensure "ending child during load prevents resurrection" (isLeft endedLoad)
    closeAgentHub loadingHub
    failedHub<-restoreHub (HubLimits 1 2) (\_ emit->emit ProviderClosed >> pure (Left "load failed")) snap >>= right
    loadFailed<-reconnectAgent failedHub forked
    failedStatus<-statusAgent failedHub Human forked >>= right
    ensure "provider failure while loading releases capacity and permits retry"
      (isLeft loadFailed && field "status" failedStatus==Just ("recovered"::T.Text) && field "reconnectable" failedStatus==Just True)
    closeAgentHub failedHub
    let wrongVersion=case snap of Object o->Object (KM.insert "schemaVersion" (Number 2) o); _->Null
    invalid<-restoreHub (HubLimits 4 2) launch wrongVersion
    ensure "unknown persistence schema rejected" (isLeft invalid)
    forM_ [1..1100::Int] (\n->recordAgentEvent hub second "stream" (toJSON n))
    bounded<-historyAgent hub Human second 0 100 >>= right
    ensure "bounded history reports dropped events" (historyDropped bounded>0)
    searched<-searchAgentHistory hub Human second "1099" 0 100 >>= right
    ensure "literal history search" ("1099" `BS.isInfixOf` BL.toStrict (encode searched))
    firstPage<-historyAgent hub Human second 0 7 >>= right
    nextPage<-historyAgent hub Human second (historyNextAfter firstPage) 11 >>= right
    wholePage<-historyAgent hub Human second 0 18 >>= right
    ensure "typed pagination is exclusive and composes in original order"
      (historyEvents firstPage++historyEvents nextPage==historyEvents wholePage &&
       length (historyEvents firstPage)==7 && length (historyEvents nextPage)==11 &&
       historyNextAfter nextPage==historyNextAfter wholePage && historyHasMore nextPage &&
       historyDropped firstPage==historyDropped nextPage)
    repeated<-historyAgent hub Human second 0 18 >>= right
    ensure "reading typed history does not consume events" (repeated==wholePage)
    current<-statusAgent hub Human second >>= right
    let after=maybe (error "Missing next history index") (subtract 1) (field "nextEvent" current::Maybe Int)
        large=T.replicate 600000 "x"
    forM_ [1..3::Int] (\n->recordAgentEvent hub second "large" (object ["part" .= n,"text" .= large]))
    a<-historyAgent hub Human second after 100 >>= right
    b<-historyAgent hub Human second (historyNextAfter a) 100 >>= right
    c<-historyAgent hub Human second (historyNextAfter b) 100 >>= right
    ensure "byte-limited pages make progress without losing public events"
      (all ((==1).length.historyEvents) [a,b,c] && map historyHasMore [a,b,c]==[True,True,False] &&
       map (field "part" . historyDetail) (concatMap historyEvents [a,b,c])==map Just [1..3::Int] &&
       all ((<=1024*1024).sum.map (BL.length.encode).historyEvents) [a,b,c])
    empty<-historyAgent hub Human second (historyNextAfter c) 100 >>= right
    ensure "empty history keeps the exclusive cursor" (null (historyEvents empty) && not (historyHasMore empty) && historyNextAfter empty==historyNextAfter c)
    view<-agentConversationView hub Human second Nothing >>= right
    let key=agentViewHistory view
        next=conversationHistoryNext key
        recent=maybe [] toList (agentViewRecentEvents view)
    ensure "conversation captures one ordered tail across public byte pages"
      (map historyIndex recent==[next-100..next-1] &&
       drop 97 recent==concatMap historyEvents [a,b,c] && agentViewHistoryOmitted view)
    unchanged<-agentConversationView hub Human second (Just key) >>= right
    ensure "an unchanged conversation key does not capture another tail" (isNothing (agentViewRecentEvents unchanged))
    currentSnapshot<-snapshotHub hub
    let shiftCursor agent@(Object fields)
          | field "id" agent==Just (agentIdText second)=Object (KM.insert "nextEvent" (toJSON (next+99)) fields)
        shiftCursor agent=agent
        sparseSnapshot=case currentSnapshot of
          Object fields | Just (Array agents)<-KM.lookup "agents" fields->
            Object (KM.insert "agents" (Array (V.map shiftCursor agents)) fields)
          _->error "Missing persisted agents"
    bracket (restoreHub (HubLimits 4 2) launch sparseSnapshot >>= right) closeAgentHub $ \sparseHub->do
      sparse<-agentConversationView sparseHub Human second Nothing >>= right
      ensure "a recovered cursor gap excludes entries at or before the ordinal cutoff"
        (fmap (map historyIndex . toList) (agentViewRecentEvents sparse)==Just [next-1] && agentViewHistoryOmitted sparse)
    recordAgentEvent hub second "stream" (toJSON ("successor"::T.Text))
    successor<-agentConversationView hub Human second (Just key) >>= right
    ensure "a later event cannot change an existing captured tail"
      (fmap (map historyIndex . toList) (agentViewRecentEvents successor)==Just [next-99..next] &&
       map historyIndex recent==[next-100..next-1])
  -- Concurrent startup reservations must count before provider startup finishes.
  started<-newEmptyMVar
  release<-newEmptyMVar
  let slow request _=putMVar started (startAgent request) >> readMVar release >> pure (Right (driver (startAgent request)))
  bracket (newAgentHub (HubLimits 1 1) slow) closeAgentHub $ \hub->do
    result<-newEmptyMVar
    void (forkIO (spawnAgent hub Human (spec "Slow") >>= putMVar result))
    slowId<-takeMVar started
    startingView<-agentConversationView hub Human slowId Nothing >>= right
    startingTarget<-agentQueryTarget hub slowId
    ensure "starting child rejects Query while provider setup is pending"
      (agentViewQueryBlock startingView==Just "Agent is starting." &&
        not (agentViewCanReconnect startingView) && isLeft startingTarget)
    competing<-spawnAgent hub Human (spec "Concurrent")
    ensure "starting provider reserves capacity before IO" (isLeft competing)
    putMVar release ()
    _<-takeMVar result >>= right
    pure ()
  mutableLimits<-newIORef (HubLimits 2 2)
  bracket (newAgentHubWithLimits (const (Right <$> readIORef mutableLimits)) launch) closeAgentHub $ \hub->do
    _<-spawnAgent hub Human (spec "One") >>= right
    writeIORef mutableLimits (HubLimits 1 0)
    blocked<-spawnAgent hub Human (spec "Two")
    ensure "updated limits affect future spawn" (isLeft blocked)
  bracket (newAgentHub (HubLimits 3 2) launch) closeAgentHub $ \hub->do
    owner<-registerAgent hub "Unconnected" directory ((driver (AgentId "placeholder")) {driverSessionKey="",driverCapabilities=Capabilities False False False []}) >>= right
    placeholderSnap<-snapshotHub hub
    restoredPlaceholder<-restoreHub (HubLimits 3 2) launch placeholderSnap >>= right
    _<-updateExternalAgent restoredPlaceholder owner (driver owner) >>= right
    revived<-statusAgent restoredPlaceholder Human owner >>= right
    ensure "host can explicitly reconnect recovered primary with stable ID" (field "status" revived==Just ("idle"::T.Text) && field "name" revived==Just ("Unconnected"::T.Text))
    closeAgentHub restoredPlaceholder
    (capturedTarget,_)<-agentConfiguration hub owner >>= right
    let actual=(driver owner) {driverDeliver= \turn message _ _->completedTurn turn (pure (Right (ProviderTurnResult (messageText message) False (Just "new-driver"))))}
    oldEvents<-updateExternalAgent hub owner actual >>= right
    oldEvents (ProviderUsage 10 100)
    previousView<-agentConversationView hub Human owner Nothing >>= right
    let historyOwner=conversationHistoryOwner (agentViewHistory previousView)
    oldEvents (ProviderCapabilities (driverCapabilities actual))
    settingsView<-agentConversationView hub Human owner (Just (agentViewHistory previousView)) >>= right
    sameOwner<-agentHistoryOwnerCurrent hub historyOwner
    ensure "a settings update recaptures history without retiring its body owner"
      (sameOwner && isJust (agentViewRecentEvents settingsView) &&
        conversationHistoryOwner (agentViewHistory settingsView)==historyOwner)
    newEvents<-updateExternalAgent hub owner actual >>= right
    ensure "provider replacement retires the old history owner" . not =<< agentHistoryOwnerCurrent hub historyOwner
    newEvents (ProviderUpdate "output" (object ["text" .= ("current primary"::T.Text)]))
    newEvents (ProviderUsage 20 100)
    oldEvents (ProviderUpdate "output" (object ["text" .= ("stale primary"::T.Text)]))
    oldEvents (ProviderUsage 99 100)
    publicHistory<-historyAgent hub Human owner 0 100 >>= right
    publicStatus<-statusAgent hub Human owner >>= right
    replacementView<-agentConversationView hub Human owner (Just (agentViewHistory previousView)) >>= right
    ensure "same-key external replacement does not reuse an older owner's conversation tail"
      (isJust (agentViewRecentEvents replacementView) &&
       conversationHistoryOwner (agentViewHistory replacementView)/=conversationHistoryOwner (agentViewHistory previousView))
    ensure "same-key external replacement retires the old event sink"
      ("current primary" `T.isInfixOf` T.pack (show publicHistory) && not ("stale primary" `T.isInfixOf` T.pack (show publicHistory)) &&
       (field "contextUsage" publicStatus >>= field "used")==Just (20::Int))
    staleSend<-sendAgentAt hub Human capturedTarget "Old editor query"
    ensure "captured editor submission cannot cross provider replacement" (isLeft staleSend)
    ticket<-sendAgent hub Human owner "After reconnect" >>= right
    done<-waitAgent hub Human owner ticket 1000 >>= right
    ensure "external reconnect retains ID and switches delivery callback" ((field "result" done >>= field "stopReason")==Just ("new-driver"::T.Text))
    setExternalAgentBusy hub owner True Nothing
    queuedWhileBusy<-sendAgent hub Human owner "Wait for the human conversation" >>= right
    busyResult<-waitAgent hub Human owner queuedWhileBusy 30 >>= right
    ensure "external conversation retains the prompt seat while busy"
      (field "status" busyResult==Just ("running"::T.Text))
    setExternalAgentBusy hub owner False Nothing
    releasedResult<-waitAgent hub Human owner queuedWhileBusy 1000 >>= right
    ensure "queued message runs when external conversation releases the prompt seat"
      (field "status" releasedResult==Just ("completed"::T.Text))
    let wrongTurn=actual {driverDeliver= \_ _ _ _->do
          foreignTurn<-newProviderTurnId
          completedTurn foreignTurn (pure (Right emptyTurnResult))}
    _<-updateExternalAgent hub owner wrongTurn >>= right
    wrongTicket<-sendAgent hub Human owner "Wrong receipt" >>= right
    wrongResult<-waitAgent hub Human owner wrongTicket 1000 >>= right
    ensure "a receipt for another turn cannot complete the caller's ticket successfully"
      (field "status" wrongResult==Just ("failed"::T.Text))
    child<-spawnAgent hub (Agent owner) (spec "Cancelled") >>= right
    atomically (writeTVar gate False)
    firstTicket<-sendAgent hub (Agent owner) child "Blocked delivery" >>= right
    _<-waitAgent hub Human child firstTicket 1 >>= right
    secondTicket<-sendAgent hub (Agent owner) child "Queued delivery" >>= right
    _<-cancelAgent hub (Agent owner) child >>= right
    firstResult<-waitAgent hub Human child firstTicket 1000 >>= right
    secondResult<-waitAgent hub Human child secondTicket 1000 >>= right
    ensure "cancel resolves both active and queued tickets" (field "status" firstResult==Just ("cancelled"::T.Text) && field "status" secondResult==Just ("cancelled"::T.Text))
    seen<-readTVarIO deliveries
    ensure "cancelled queued prompt was not delivered" (not (any ((=="Queued delivery").messageText.snd) seen))
  -- A human prompt can start while the previous hub delivery is completing.
  -- Its independent busy state must survive completion and cancellation alike.
  forM_ [False,True] $ \cancelCurrent -> do
    deliveryStarted<-newEmptyMVar
    releaseDelivery<-newEmptyMVar
    delivered<-newTVarIO (0::Int)
    let externalDriver=(driver (AgentId "external-race"))
          {driverDeliver= \turn message _ _->completedTurn turn $ do
             atomically (modifyTVar' delivered (+1))
             void (tryPutMVar deliveryStarted ())
             readMVar releaseDelivery
             pure (Right (if cancelCurrent && messageTicket message==1 then ProviderTurnCancelled "cancelled" else emptyTurnResult))
          ,driverCancel=void (tryPutMVar releaseDelivery ())}
    bracket (newAgentHub (HubLimits 1 0) launch) closeAgentHub $ \hub->do
      ident<-registerAgent hub "Human prompt race" directory externalDriver >>= right
      current<-sendAgent hub Human ident "First delivery" >>= right
      takeMVar deliveryStarted
      setExternalAgentBusy hub ident True Nothing
      if cancelCurrent then void (cancelAgent hub Human ident >>= right) else putMVar releaseDelivery ()
      completed<-waitAgent hub Human ident current 1000 >>= right
      ensure "in-flight external delivery settles" (field "status" completed==Just (if cancelCurrent then "cancelled" else "completed"::T.Text))
      let awaitSettled=do
            currentState<-statusAgent hub Human ident >>= right
            if field "currentTicket" currentState==Just Null && field "status" currentState==Just ("running"::T.Text)
              then pure () else threadDelay 1000 >> awaitSettled
      settled<-timeout 1000000 awaitSettled
      ensure "settled external agent still reports its human prompt running" (settled==Just ())
      queued<-sendAgent hub Human ident "After human prompt began" >>= right
      pending<-waitAgent hub Human ident queued 30 >>= right
      ensure "human busy update during delivery survives finish and cancel" (field "status" pending==Just ("running"::T.Text))
      ensure "next external delivery cannot overlap the human prompt" . (==1) =<< readTVarIO delivered
      setExternalAgentBusy hub ident False Nothing
      released<-waitAgent hub Human ident queued 1000 >>= right
      ensure "external delivery resumes only after human busy clears" (field "status" released==Just ("completed"::T.Text))
  -- Provider cancellation is a barrier, including when no prompt was running.
  cancelStarted <- newEmptyMVar
  cancelRelease <- newEmptyMVar
  let cancellingDriver = (driver (AgentId "cancel-test"))
        { driverCancel = putMVar cancelStarted () >> readMVar cancelRelease }
  cancelBlocked <- bracket (newAgentHub (HubLimits 2 1) (\_ _ -> pure (Right cancellingDriver))) closeAgentHub $ \hub -> do
    ident <- spawnAgent hub Human (spec "Cancellation barrier") >>= right
    withAsync (cancelAgent hub Human ident) $ \operation -> do
      takeMVar cancelStarted
      incoming <- sendAgent hub Human ident "After cancel began"
        `finally` void (tryPutMVar cancelRelease ())
      _ <- wait operation >>= right
      pure (isLeft incoming)
  reconnectPath <- bracket (newAgentHub (HubLimits 2 1) launch) closeAgentHub $ \hub -> do
    ident <- registerAgent hub "Changing project" directory (driver (AgentId "primary")) >>= right
    _ <- updateExternalAgent hub ident ((driver ident) {driverDirectory=directory </> "different-project"}) >>= right
    current <- statusAgent hub Human ident >>= right
    pure (field "cwd" current == Just (T.pack (directory </> "different-project")))
  startupEntered <- newEmptyMVar
  startupHold <- newEmptyMVar
  let blockedLaunch _ _ = putMVar startupEntered () >> takeMVar startupHold
  interruptEscapes <- bracket (newAgentHub (HubLimits 2 1) blockedLaunch) closeAgentHub $ \hub ->
    withAsync (spawnAgent hub Human (spec "Interrupted startup")) $ \operation -> do
      takeMVar startupEntered
      cancel operation
      outcome <- waitCatch operation
      pure $ case outcome of
        Left err -> case fromException err :: Maybe SomeAsyncException of
          Just _ -> True
          Nothing -> False
        Right _ -> False
  let failures = [label | (label,passed) <-
        [("cancellation blocks new delivery until provider settles",cancelBlocked)
        ,("reconnect updates the authenticated workspace",reconnectPath)
        ,("async cancellation escapes provider error handling",interruptEscapes)], not passed]
  ensure (unlines failures) (null failures)
  finished<-timeout 1000000 (pure ())
  ensure "test completes" (finished==Just ())
  controlChecks directory
  putStrLn "agent hub checks passed"

controlChecks :: FilePath -> IO ()
controlChecks directory=do
  configGate<-newTVarIO False
  promptGate<-newTVarIO False
  configuring<-newEmptyMVar
  prompting<-newEmptyMVar
  callback<-newEmptyMVar
  steerEntered<-newEmptyMVar
  releaseSteer<-newEmptyMVar
  steers<-newIORef []
  let initial=Capabilities False True True [ConfigChoice "model" "model" "a" [("a","A"),("b","B")]]
      updated=initial {configChoices=[ConfigChoice "model" "model" "b" [("a","A"),("b","B")]]}
      driver=AgentDriver directory "private-control-key" initial
        (\settings->if null settings then pure (Right initial) else do
          putMVar configuring (); atomically (readTVar configGate >>= check . not); pure (Right updated))
        (\turn _ _ _->completedTurn turn $ do putMVar prompting (); atomically (readTVar promptGate >>= check . not); pure (Right emptyTurnResult))
        (atomically (writeTVar promptGate False)) (atomically (writeTVar promptGate False))
        (\_ message _ submission->do
          when (messageText message=="held correction") (putMVar steerEntered () >> readMVar releaseSteer)
          admitted<-atomically (claimProviderSubmission submission)
          if admitted then modifyIORef' steers (++[message]) >> pure (Right ()) else pure (Left "Steering retired."))
      launch _ emit=putMVar callback emit >> pure (Right driver)
      right=either (error.T.unpack) pure
      ensure label condition=unless condition (error label)
      field key value=parseMaybe (withObject "field" (.:key)) value
      left (Left _)=True; left _=False
      waitSignal cell=timeout 2000000 (takeMVar cell) >>= maybe (error "Child control fixture timed out") pure
  bracket (newAgentHub (HubLimits 2 1) launch) closeAgentHub $ \hub->do
    parent<-registerAgent hub "Parent" directory driver >>= right
    child<-spawnAgent hub (Agent parent) (SpawnSpec "Child" "Test" directory Shared Fresh Nothing Nothing) >>= right
    emit<-takeMVar callback
    unknown<-configureAgent hub child "permission" "allow"
    ensure "host child configuration rejects authority/unadvertised choices" (left unknown)
    atomically (writeTVar configGate True)
    withAsync (configureAgent hub child "model" "b") $ \setting->do
      waitSignal configuring
      ticket<-sendAgent hub Human child "queued during configuration" >>= right
      blocked<-statusAgent hub Human child >>= right
      ensure "configuration reserves the child before queued delivery" (field "queued" blocked==Just (1::Int) && field "currentTicket" blocked==Just Null && field "status" blocked==Just ("configuring"::T.Text))
      atomically (writeTVar configGate False)
      ensure "configuration completes" . (==Right ()) =<< wait setting
      _<-waitAgent hub Human child ticket 2000 >>= right
      waitSignal prompting
    emit (ProviderUsage 42 100)
    emit (ProviderUsage (-1) 0)
    usage<-statusAgent hub Human child >>= right
    ensure "only valid live context usage is retained" ((field "contextUsage" usage >>= field "used")==Just (42::Integer))
    atomically (writeTVar promptGate True)
    ticket<-sendAgent hub (Agent parent) child "parent task" >>= right
    waitSignal prompting
    busy<-configureAgent hub child "model" "a"
    ensure "busy child rejects model changes" (left busy)
    _<-steerAgent hub child "human correction" >>= right
    observed<-readIORef steers
    ensure "human child steer preserves parent user-seat ownership" (case observed of [m]->messageAuthor m==Human && not (messageIsUserSeat m); _->False)
    atomically (writeTVar promptGate False)
    _<-waitAgent hub Human child ticket 2000 >>= right
    idleSteer<-steerAgent hub child "must remain a draft"
    ensure "idle steering never creates an unowned prompt" (left idleSteer)
    (beforeCancel,_)<-agentConfiguration hub child >>= right
    _<-cancelAgent hub Human child >>= right
    staleQuery<-sendAgentAt hub Human beforeCancel "must not resume after cancellation"
    ensure "cancellation retires a captured editor query even after returning idle" (left staleQuery)
    (afterCancel,_)<-agentConfiguration hub child >>= right
    freshTicket<-sendAgentAt hub Human afterCancel "fresh editor query" >>= right
    _<-waitAgent hub Human child freshTicket 2000 >>= right
    waitSignal prompting
    directTicket<-sendAgent hub Human child "direct message after cancellation" >>= right
    _<-waitAgent hub Human child directTicket 2000 >>= right
    waitSignal prompting
    atomically (writeTVar configGate True)
    withAsync (configureAgent hub child "model" "a") $ \setting->do
      waitSignal configuring
      cancel setting
    recoveredSlot<-statusAgent hub Human child >>= right
    ensure "asynchronous cancellation releases the configuration reservation" (field "status" recoveredSlot==Just ("idle"::T.Text))
    withAsync (configureAgent hub child "model" "a") $ \setting->do
      waitSignal configuring
      _<-endAgent hub Human child >>= right
      atomically (writeTVar configGate False)
      outcome<-wait setting
      ensure "configuration completion cannot revive an ended driver" (left outcome)
    top<-spawnAgent hub Human (SpawnSpec "Human controlled" "Test" directory Shared Fresh Nothing Nothing) >>= right
    _<-takeMVar callback
    atomically (writeTVar promptGate True)
    topTicket<-sendAgent hub Human top "human task" >>= right
    waitSignal prompting
    _<-steerAgent hub top "human user-seat correction" >>= right
    allSteers<-readIORef steers
    ensure "top-level steering keeps the human user seat" (case reverse allSteers of m:_->messageAuthor m==Human && messageIsUserSeat m; _->False)
    atomically (writeTVar promptGate False)
    _<-waitAgent hub Human top topTicket 2000 >>= right
    emit (ProviderCapabilities initial)
    emit (ProviderUsage 99 100)
    ended<-statusAgent hub Human child >>= right
    ensure "late capabilities and usage from ended providers are ignored" (field "status" ended==Just ("ended"::T.Text) && field "contextUsage" ended==Just Null)
    configuredPrimary<-configureAgent hub parent "model" "b"
    ensure "primary configuration uses the same hub control operation" (configuredPrimary==Right ())
    waitSignal configuring
    (primaryReceipt,_)<-agentConfiguration hub parent >>= right
    primaryTurn<-newProviderTurnId
    setExternalAgentBusy hub parent True (Just primaryTurn)
    _<-steerAgentAt hub primaryReceipt primaryTurn "primary human correction" >>= right
    primarySteers<-readIORef steers
    ensure "external primary steering retains the human user seat" (case reverse primarySteers of m:_->messageAuthor m==Human && messageIsUserSeat m; _->False)
    successor<-newProviderTurnId
    setExternalAgentBusy hub parent True (Just successor)
    staleSteer<-steerAgentAt hub primaryReceipt primaryTurn "stale correction"
    afterStale<-readIORef steers
    ensure "an editor submission for a completed turn cannot reach the successor"
      (left staleSteer && afterStale==primarySteers)
    _<-steerAgentAt hub primaryReceipt successor "current correction" >>= right
    withAsync (steerAgentAt hub primaryReceipt successor "held correction") $ \steering->do
      waitSignal steerEntered
      _<-cancelAgent hub Human parent >>= right
      putMVar releaseSteer ()
      rejected<-wait steering
      afterCancellation<-readIORef steers
      ensure "cancelling a Hub control retires its send before a held driver can claim it"
        (left rejected && all ((/="held correction").messageText) afterCancellation)
    expiredSteer<-steerAgentAt hub primaryReceipt successor "expired correction"
    ensure "primary cancellation retires captured steering" (left expiredSteer)
    (beforeOwnerCancel,_)<-agentConfiguration hub parent >>= right
    cancelExternalAgentControls hub parent
    ownerReceiptCurrent<-agentConfigurationCurrent hub beforeOwnerCancel
    ensure "owner-native primary cancellation retires captured controls" (not ownerReceiptCurrent)
    setExternalAgentBusy hub parent False Nothing
    idlePrimary<-steerAgent hub parent "keep draft"
    ensure "idle primary steering does not create a new prompt" (left idlePrimary)

-- | Small fake drivers that complete synchronously retain one immutable result.
-- Actual send admission and asynchronous reply ownership are checked with ACP.
emptyTurnResult :: ProviderTurnResult
emptyTurnResult=ProviderTurnResult "" False Nothing

completedTurn :: ProviderTurnId -> IO (Either T.Text ProviderTurnResult) -> IO (Either T.Text ProviderTurn)
completedTurn turn action=do
  result<-action
  pure $ case result of
    Left reason->Left reason
    Right value->Right (ProviderTurn turn (ProviderReply (pure (Just (Right value))) (pure (Right value)) (pure ())) (pure ()))
