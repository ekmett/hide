-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings, StrictData #-}
-- |
-- Module      : Hide.AgentHub
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings, StrictData
--
-- Agent identities, relationships, message tickets and bounded history in STM.
--
-- Reservations enforce live limits before provider startup. Each agent has a
-- worker that delivers queued prompts outside the state transaction. The host
-- supplies authenticated actors; ancestry controls cancellation and termination.
-- Recovery retains identities and history without replaying queues or implicitly
-- starting providers. Public descriptions and private resume snapshots differ.
module Hide.AgentHub
  ( AgentHub, AgentId(..), AgentSummary(..), agentSummaries, agentSummary, AgentConfigRef, agentConfigAgent, agentQueryTarget, agentConfiguration, agentConfigurationCurrent, agentControlPending, configureAgentAt, Actor(..), HubLimits(..), SpawnSpec(..), Context(..), Workspace(..)
  , AgentDriver(..), DriverEvent(..), StartProvider, StartRequest(..), PrivateSource(..), HubMessage(..)
  , Capabilities(..), ConfigChoice(..)
  , AgentConversationView(..), AgentConversationHistory(..), AgentHistoryRef, agentConversationView, agentHistoryOwnerCurrent
  , AgentDirectoryRow(..), agentDirectoryRows, agentDirectoryRow
  , newAgentHub, newAgentHubWithLimits, closeAgentHub, spawnAgent, spawnAgentWithTask, reconnectAgent, registerAgent, updateExternalAgent, setExternalAgentBusy, setExternalAgentWork, cancelExternalAgentControls, renameAgent, renameAgentIfNamed
  , configureAgent, agentSteeringTurn, steerAgent, steerAgentAt, listAgents, statusAgent, sendAgent, sendAgentAt, waitAgent, cancelAgent, endAgent
  , HistoryEvent(..), HistoryPage(..), historyAgent, searchAgentHistory, recordAgentEvent, snapshotHub, restoreHub, restoreHubWithLimits
  ) where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.STM
import Control.Exception (SomeException, SomeAsyncException, fromException, throwIO, try, mask, onException, finally)
import Control.Monad (unless, void, forM_)
import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl)
import Data.Foldable (toList)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe,isJust,isNothing)
import qualified Data.Sequence as Q
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (isAbsolute)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Hide.Plugin.Provider
import Hide.Plugin.Agent
import Hide.Plugin.AgentDirectory (AgentSummary(..))
import Hide.Plugin.AgentServices (HistoryEvent(..),HistoryPage(..))
import qualified Data.Text.Encoding as TE

data HubLimits = HubLimits { totalActiveAgents :: Int, directSubagents :: Int } deriving (Eq,Show)
-- | Opaque receipt for one agent incarnation, advertised configuration and
-- cancellation lifetime. It contains only the stable ID and owner counters.
data AgentConfigRef = AgentConfigRef !AgentId !Int !Int !Int deriving (Eq,Show)
-- | Exact agent captured by a configuration dialog.
agentConfigAgent :: AgentConfigRef -> AgentId
agentConfigAgent (AgentConfigRef ident _ _ _)=ident

-- | A read-only transcript lifetime. Controls retain their own stricter
-- configuration and cancellation receipts.
data AgentHistoryRef = AgentHistoryRef !AgentId !Int deriving Eq

-- | Changes to this small key require a new history source. Usage, queued
-- counts and the current turn can change without affecting that source.
data AgentConversationHistory = AgentConversationHistory
  { conversationHistoryOwner :: !AgentHistoryRef
  , conversationHistoryName :: !Text
  , conversationHistoryParent :: !(Maybe Text)
  , conversationHistoryStatus :: !Text
  , conversationHistoryNext :: !Int
  } deriving Eq

data AgentConversationView = AgentConversationView
  { agentViewHistory :: !AgentConversationHistory
  , agentViewRecentEvents :: !(Maybe (Q.Seq HistoryEvent))
  , agentViewHistoryOmitted :: !Bool
  , agentViewChoices :: ![ConfigChoice]
  , agentViewUsage :: !(Maybe (Integer,Integer))
  , agentViewQueued :: !Int
  , agentViewQueryBlock :: !(Maybe Text)
  , agentViewCanReconnect :: !Bool
  , agentViewCanSteer :: !Bool
  , agentViewBusy :: !Bool
  , agentViewLive :: !Bool
  }

data AgentDirectoryRow = AgentDirectoryRow
  { directoryRowId :: !AgentId, directoryRowName :: !Text
  , directoryRowStatus :: !Text, directoryRowParent :: !(Maybe Text)
  , directoryRowCanReconnect :: !Bool }

data Phase = Starting | Idle | Running | Cancelling | Ended | Failed | Recovered deriving (Eq,Show)
-- History/queue limits must release their old roots during publication. In
-- particular, a lazy dropped-event counter keeps every discarded Entry alive.
data Entry = Entry
  { entryId :: AgentId, entryParent :: Maybe AgentId, entrySpec :: SpawnSpec, entryPhase :: Phase
  , entryDriver :: Maybe AgentDriver, entryKey :: Maybe Text, entryCaps :: Capabilities
  , entryQueue :: Q.Seq HubMessage, entryCurrent :: Maybe HubMessage
  , entryResults :: M.Map Int (Either Text Value), entryNextTicket :: Int
  , entryHistory :: Q.Seq HistoryEvent, entryHistoryBytes :: Int, entryNextEvent :: Int
  , entryDropped :: Int, entryExternal :: Bool, entryCancelPending :: Bool, entryExternalBusy :: Bool
  , entryControl :: Maybe (Int,Text,Maybe ProviderSubmission), entryUsage :: Maybe (Integer,Integer), entryEpoch :: Int, entryCapsVersion :: Int, entryCancelVersion :: !Int
  , entrySteerTurn :: !(Maybe ProviderTurnId) }
data HubState = HubState { hubEntries :: M.Map AgentId Entry, hubNextId :: Int, hubClosed :: Bool, hubLastLimits :: HubLimits }
data AgentHub = AgentHub (FilePath -> IO (Either Text HubLimits)) StartProvider (TVar HubState)

emptyCaps :: Capabilities
emptyCaps=Capabilities False False False []

newAgentHub :: HubLimits -> StartProvider -> IO AgentHub
newAgentHub limits launcher = case checkedLimits limits of
  Left err -> ioError (userError (T.unpack err))
  Right checked -> do
    hub@(AgentHub _ _ ref) <- newAgentHubWithLimits (const (pure (Right checked))) launcher
    atomically $ modifyTVar' ref $ \state -> state {hubLastLimits = checked}
    pure hub

newAgentHubWithLimits :: (FilePath -> IO (Either Text HubLimits)) -> StartProvider -> IO AgentHub
newAgentHubWithLimits limits launcher=AgentHub limits launcher <$> newTVarIO (HubState M.empty 1 False (HubLimits 8 4))

checkedLimits :: HubLimits -> Either Text HubLimits
checkedLimits limits=if totalActiveAgents limits>=1 && totalActiveAgents limits<=128 && directSubagents limits>=0 && directSubagents limits<=128 then Right limits else Left "Invalid configured agent limits."

active :: Entry -> Bool
active entry=entryPhase entry `elem` [Starting,Idle,Running,Cancelling]

validActor :: Actor -> HubState -> Either Text ()
validActor Human _=Right ()
validActor (Agent ident) state=case M.lookup ident (hubEntries state) of
  Just entry | active entry->Right ()
  _->Left "The calling agent is not active."

validateName :: Text -> Either Text Text
validateName raw=let name=T.strip raw in
  if T.null name || T.length name>80 || T.any isControl name then Left "Agent names must contain 1–80 characters without control characters." else Right name

nameFree :: Maybe AgentId -> Text -> HubState -> Bool
nameFree excluded name state=all (\entry->Just (entryId entry)==excluded || T.toCaseFold (spawnName (entrySpec entry))/=T.toCaseFold name) (M.elems (hubEntries state))

validateSpec :: SpawnSpec -> Either Text SpawnSpec
validateSpec spec=do
  name<-validateName (spawnName spec)
  unless (not (T.null (T.strip (spawnTask spec))) && T.length (spawnTask spec)<=65536 && not (T.any (=='\0') (spawnTask spec))) (Left "Agent task must contain 1–65536 characters without NUL.")
  unless (isAbsolute (spawnDirectory spec) && length (spawnDirectory spec)<=32768 && '\0' `notElem` spawnDirectory spec) (Left "Agent working directory must be absolute.")
  unless (all (maybe True (\x->not (T.null x) && T.length x<=4096)) [spawnModel spec,spawnEffort spec]) (Left "Invalid model or effort identifier.")
  case spawnWorkspace spec of
    Worktree ref branch nameHint->unless (all (maybe True (\x->not (T.null x) && T.length x<=4096 && not (T.any isControl x))) [ref,branch,nameHint]) (Left "Invalid worktree option.")
    _->pure ()
  pure spec {spawnName=name}

reserve :: AgentHub -> HubLimits -> Actor -> SpawnSpec -> Bool -> STM (Either Text (Entry,Maybe PrivateSource))
reserve (AgentHub _ _ ref) limits actor raw external=do
  state<-readTVar ref
  case prepare state of
    Left err->pure (Left err)
    Right (spec,source)->do
      let ident=AgentId ("agent-"<>T.pack (show (hubNextId state)))
          entry=appendEvent "created" actor (object ["name" .= spawnName spec,"task" .= spawnTask spec])
            (Entry ident (case actor of Human->Nothing; Agent parent->Just parent) spec Starting Nothing Nothing emptyCaps Q.empty Nothing M.empty 1 Q.empty 0 1 0 external False False Nothing Nothing 1 0 0 Nothing)
      writeTVar ref $! state {hubEntries=M.insert ident entry (hubEntries state),hubNextId=hubNextId state+1,hubLastLimits=limits}
      pure (Right (entry,source))
  where
    prepare state=do
      validActor actor state
      unless (not (hubClosed state)) (Left "Agent directory is closed.")
      unless (M.size (hubEntries state)<1024) (Left "Agent directory capacity reached.")
      spec<-validateSpec raw
      unless (nameFree Nothing (spawnName spec) state) (Left "An agent already has that name.")
      unless (length (filter active (M.elems (hubEntries state)))<totalActiveAgents limits) (Left "Total active-agent limit reached.")
      case actor of
        Agent parent->unless (length [() | entry<-M.elems (hubEntries state),entryParent entry==Just parent,active entry]<directSubagents limits) (Left "Direct sub-agent limit reached.")
        Human->pure ()
      source<-case spawnContext spec of
        Fresh->pure Nothing
        Fork ident->case M.lookup ident (hubEntries state) of
          Just entry | active entry && supportsFork (entryCaps entry),Just key<-entryKey entry->do
            unless (actor==Human || actor==Agent ident) (Left "An agent may only fork its own provider session.")
            pure (Just (PrivateSource ident key))
          _->Left "The source provider does not advertise live session forking."
      pure (spec,source)

-- | Reserve and start an agent. This operation does not enqueue spawnTask;
-- the caller must explicitly send its first message.
spawnAgent :: AgentHub -> Actor -> SpawnSpec -> IO (Either Text AgentId)
spawnAgent hub@(AgentHub readLimits launcher _) actor spec=mask $ \restore->do
  limits<-restore (safeCall (readLimits (spawnDirectory spec)))
  reserved<-case limits >>= checkedLimits of Left err->pure (Left err); Right effective->atomically (reserve hub effective actor spec False)
  case reserved of
    Left err->pure (Left err)
    Right (entry,source)->do
      let ident=entryId entry
          abort=failStart hub ident "Agent startup cancelled."
      started<-restore (safeCall (launcher (StartRequest ident actor (entrySpec entry) source Nothing) (recordDriverEvent hub ident (entryEpoch entry)))) `onException` abort
      case started of
        Left err->failStart hub ident err >> pure (Left err)
        Right driver->do
          configured<-restore (configureDriver (entrySpec entry) driver) `onException` (stopQuiet driver >> abort)
          case configured of
            Left err->stopQuiet driver >> failStart hub ident err >> pure (Left err)
            Right configuredDriver->do
              accepted<-installDriver hub ident (entryEpoch entry) configuredDriver
              if not accepted then stopQuiet driver >> pure (Left "Agent ended during startup.") else pure (Right ident)

-- Only the human-facing host calls this hook; it is absent from agent tools.
-- Reserve under the same STM lock as spawn, retaining identity and history.
-- | Reserve/start a child and enqueue its assigned task. Failure or interruption
-- after creation ends that exact child; it never leaves an unassigned provider.
spawnAgentWithTask :: AgentHub -> Actor -> SpawnSpec -> IO (Either Text (AgentId,Int))
spawnAgentWithTask hub actor spec=mask $ \restore->do
  created<-restore (spawnAgent hub actor spec)
  case created of
    Left err->pure (Left err)
    Right ident->do
      let cleanup=void (endAgent hub actor ident)
      (do
        queued<-sendAgent hub actor ident (spawnTask spec)
        case queued of
          Left err->cleanup >> pure (Left err)
          Right ticket->pure (Right (ident,ticket))) `onException` cleanup

reconnectAgent :: AgentHub -> AgentId -> IO (Either Text ())
reconnectAgent hub@(AgentHub readLimits launcher ref) ident=mask $ \restore->do
  previous<-M.lookup ident . hubEntries <$> readTVarIO ref
  loaded<-case previous of
    Just entry->restore (safeCall (readLimits (spawnDirectory (entrySpec entry))))
    Nothing->pure (Left "Unknown agent.")
  reserved<-atomically $ do
    state<-readTVar ref
    case loaded >>= checkedLimits >>= \limits->do
      unless (not (hubClosed state)) (Left "Agent directory is closed.")
      entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
      unless (entryPhase entry==Recovered && not (entryExternal entry)) (Left "Select a recovered child agent to reconnect.")
      key<-maybe (Left "No saved provider session is available.") Right (entryKey entry)
      unless (supportsResume (entryCaps entry)) (Left "The saved provider does not support session loading.")
      unless (length (filter active (M.elems (hubEntries state)))<totalActiveAgents limits) (Left "Total active-agent limit reached.")
      forM_ (entryParent entry) $ \parent->
        unless (length [() | other<-M.elems (hubEntries state),entryParent other==Just parent,active other]<directSubagents limits) (Left "Direct sub-agent limit reached.")
      pure (entry,key,limits) of
        Left err->pure (Left err)
        Right (entry,key,limits)->do
          let reconnecting=appendEvent "reconnecting" Human Null entry {entryPhase=Starting,entryEpoch=entryEpoch entry+1,entryCapsVersion=0,entryControl=Nothing,entryUsage=Nothing}
          writeTVar ref $! state {hubEntries=M.insert ident reconnecting (hubEntries state),hubLastLimits=limits}
          pure (Right (reconnecting,key))
  case reserved of
    Left err->pure (Left err)
    Right (entry,key)->do
      let failed reason=atomically $ modifyTVar' ref $ \state->state {hubEntries=M.adjust
            (\current->if entryPhase current `elem` [Starting,Failed] then
              appendEvent "reconnect_failed" Human (String (boundedError reason)) current {entryPhase=Recovered} else current) ident (hubEntries state)}
          request=StartRequest ident Human (entrySpec entry) Nothing (Just key)
      started<-restore (safeCall (launcher request (recordDriverEvent hub ident (entryEpoch entry)))) `onException` failed "Agent reconnect cancelled."
      case started of
        Left err->failed err >> pure (Left err)
        Right driver
          | driverSessionKey driver/=key || driverDirectory driver/=spawnDirectory (entrySpec entry)->do
              stopQuiet driver
              failed "Provider changed the recovered session or workspace."
              pure (Left "Provider changed the recovered session or workspace.")
          | otherwise->do
              accepted<-installDriver hub ident (entryEpoch entry) driver
              if accepted then pure (Right ()) else do
                stopQuiet driver
                failed "Agent ended or disconnected during reconnect."
                pure (Left "Agent ended or disconnected during reconnect.")

registerAgent :: AgentHub -> Text -> FilePath -> AgentDriver -> IO (Either Text AgentId)
registerAgent hub@(AgentHub readLimits _ _) name directory driver=mask $ \restore ->do
  limits<-restore (safeCall (readLimits directory))
  reserved<-case limits >>= checkedLimits of Left err->pure (Left err); Right effective->atomically (reserve hub effective Human (SpawnSpec name "Human-driven conversation" directory Shared Fresh Nothing Nothing) True)
  case reserved of
    Left err->pure (Left err)
    Right (entry,_)->do
      accepted<-installDriver hub (entryId entry) (entryEpoch entry) driver
      if accepted then pure (Right (entryId entry)) else pure (Left "Agent directory closed during registration.")

-- | Bind a new external provider incarnation while retaining the public agent ID.
-- The returned event sink belongs to that incarnation: replacement retires it
-- even if the provider session key is reused. Capability refresh uses the sink
-- instead of replacing the driver. This host hook is absent from tool decoders.
updateExternalAgent :: AgentHub -> AgentId -> AgentDriver -> IO (Either Text (DriverEvent -> IO ()))
updateExternalAgent hub@(AgentHub readLimits _ ref) ident driver=mask $ \restore->do
  loaded<-restore (safeCall (readLimits (driverDirectory driver)))
  result<-atomically $ do
    state<-readTVar ref
    case loaded >>= checkedLimits of
      Left err->pure (Left err)
      Right limits->case M.lookup ident (hubEntries state) of
        Just entry | entryExternal entry && (active entry || entryPhase entry==Recovered),not (hubClosed state)->do
          let reviving=entryPhase entry==Recovered
          if reviving && length (filter active (M.elems (hubEntries state)))>=totalActiveAgents limits then pure (Left "Total active-agent limit reached.") else do
            retireControlSubmission entry
            let next=appendEvent "provider_updated" Human Null entry {entryDriver=Just driver,entryKey=if T.null (driverSessionKey driver) then Nothing else Just (driverSessionKey driver),entryCaps=driverCapabilities driver,entryCapsVersion=0,entryEpoch=entryEpoch entry+1,entryControl=Nothing,entryUsage=Nothing,entrySteerTurn=Nothing,entrySpec=(entrySpec entry) {spawnDirectory=driverDirectory driver},entryPhase=if reviving then Idle else entryPhase entry}
            writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state),hubLastLimits=limits}
            pure (Right (reviving,entryEpoch next))
        _->pure (Left "Unknown or ended external agent.")
  case result of
    Left err->pure (Left err)
    Right (reviving,epoch)->do
      if reviving then void (forkIOWithUnmask (\unmask->unmask (worker hub ident))) else pure ()
      pure (Right (recordDriverEvent hub ident epoch))

setExternalAgentBusy :: AgentHub -> AgentId -> Bool -> Maybe ProviderTurnId -> IO ()
setExternalAgentBusy hub ident busy turn=setExternalAgentWork hub ident busy turn Nothing

-- The cancellation action belongs to this published work. cancelAgent captures
-- the driver in the same STM transaction that retires its Hub reservation.
setExternalAgentWork :: AgentHub -> AgentId -> Bool -> Maybe ProviderTurnId -> Maybe (IO ()) -> IO ()
setExternalAgentWork (AgentHub _ _ ref) ident busy turn cancelWork=atomically $ modifyTVar' ref $ \state->state {hubEntries=M.adjust update ident (hubEntries state)}
  where
    update entry
      | entryExternal entry && entryPhase entry `elem` [Idle,Running,Cancelling] =
          let driver=case (cancelWork,entryDriver entry) of
                (Just cancel,Just current)->let next=current {driverCancel=cancel} in next `seq` Just next
                _->entryDriver entry
              updated=entry {entryExternalBusy=busy,entrySteerTurn=turn,entryDriver=driver}
          in driver `seq` if entryCurrent entry==Nothing && entryPhase entry/=Cancelling
             then updated {entryPhase=restingPhase updated} else updated
      | otherwise=entry

-- | The external prompt owner cancels its UI/protocol turn synchronously.
-- Retire captured controls first; this grants no authority and does not cancel
-- unrelated hub deliveries or manufacture a later UI cancellation callback.
cancelExternalAgentControls :: AgentHub -> AgentId -> IO ()
cancelExternalAgentControls (AgentHub _ _ ref) ident=atomically $ do
  state<-readTVar ref
  forM_ (M.lookup ident (hubEntries state)) $ \entry->
    if entryExternal entry && active entry then do
      retired<-retireControls entry
      writeTVar ref $! state {hubEntries=M.insert ident retired (hubEntries state)}
    else pure ()

retireControlSubmission :: Entry -> STM ()
retireControlSubmission entry=case entryControl entry of
  Just (_,_,Just submission)->retireProviderSubmissionSTM submission
  _->pure ()

retireControls :: Entry -> STM Entry
retireControls entry=do
  retireControlSubmission entry
  pure entry {entryCancelVersion=entryCancelVersion entry+1,entrySteerTurn=Nothing,
    entryControl=fmap (\(token,_,_)->(token,"cancelled",Nothing)) (entryControl entry)}

-- The host's prompt seat outlives individual hub deliveries and cancellations.
restingPhase :: Entry -> Phase
restingPhase entry=if entryExternalBusy entry then Running else Idle

configureDriver :: SpawnSpec -> AgentDriver -> IO (Either Text AgentDriver)
configureDriver spec driver
  | not (isAbsolute (driverDirectory driver)) || length (driverDirectory driver)>32768 || '\0' `elem` driverDirectory driver=pure (Left "Provider returned an invalid working directory.")
  | T.null (driverSessionKey driver) || T.length (driverSessionKey driver)>65536=pure (Left "Provider returned an invalid session identity.")
  | otherwise=case traverse choose [("model",spawnModel spec),("thought_level",spawnEffort spec)] of
      Left err->pure (Left err)
      Right settings->fmap (\caps -> driver {driverCapabilities=caps}) <$> safeCall (driverConfigure driver (concat settings))
  where choose (_,Nothing)=Right []
        choose (category,Just value)=case [configId choice | choice<-configChoices (driverCapabilities driver),configCategory choice==category,value `elem` map fst (configValues choice)] of
          [ident]->Right [(ident,value)]
          _->Left "Requested model or effort is not uniquely advertised by this provider."

installDriver :: AgentHub -> AgentId -> Int -> AgentDriver -> IO Bool
installDriver hub@(AgentHub _ _ ref) ident epoch driver=do
  accepted<-atomically $ do
    state<-readTVar ref
    case M.lookup ident (hubEntries state) of
      Just entry | entryPhase entry==Starting && entryEpoch entry==epoch && not (hubClosed state)->do
        let next=appendEvent "ready" Human Null entry {entryDriver=Just driver,entryKey=if T.null (driverSessionKey driver) then Nothing else Just (driverSessionKey driver),entryCaps=if entryCapsVersion entry==0 then driverCapabilities driver else entryCaps entry,entryPhase=Idle,entrySpec=(entrySpec entry) {spawnDirectory=driverDirectory driver}}
        writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state)}
        pure True
      _->pure False
  if accepted then void (forkIOWithUnmask (\unmask->unmask (worker hub ident))) >> pure True else pure False

failStart :: AgentHub -> AgentId -> Text -> IO ()
failStart (AgentHub _ _ ref) ident reason=atomically $ modifyTVar' ref $ \state->state {hubEntries=M.adjust
  (\entry->if entryPhase entry==Starting then appendEvent "failed" Human (String (boundedError reason)) entry {entryPhase=Failed} else entry) ident (hubEntries state)}

-- Each agent has a single prompt worker. The shared STM reservation protects
-- limits even when startup is slow or concurrent; provider IO never holds it.
worker :: AgentHub -> AgentId -> IO ()
worker hub@(AgentHub _ _ ref) ident = do
  turn<-newProviderTurnId
  next <- atomically $ do
    state <- readTVar ref
    case M.lookup ident (hubEntries state) of
      Nothing -> pure Nothing
      Just entry
        | not (active entry) -> pure Nothing
        | entryPhase entry == Cancelling -> retry
        -- The primary conversation owns its prompt until its host releases it.
        | entryExternalBusy entry || isJust (entryControl entry) -> retry
        | otherwise -> case Q.viewl (entryQueue entry) of
            Q.EmptyL -> retry
            message Q.:< rest -> do
              let updated = appendEvent "message_started" (messageAuthor message)
                    (object ["ticket" .= messageTicket message])
                    entry {entryQueue = rest, entryCurrent = Just message, entryPhase = Running,
                      entrySteerTurn=if entryExternal entry then Nothing else Just turn}
              writeTVar ref $! state {hubEntries = M.insert ident updated (hubEntries state)}
              pure ((message,) <$> entryDriver entry)
  case next of
    Nothing -> pure ()
    Just (message, driver) -> do
      submission<-newProviderSubmission
      result<-safeCall (do
        admitted<-driverDeliver driver turn message [] submission
        case admitted of
          Left err->pure (Left err)
          Right receipt
            | providerTurnId receipt==turn->awaitProviderReply (providerTurnReply receipt)
            | otherwise->pure (Left "Provider returned a receipt for the wrong turn.")) `finally` retireProviderSubmission submission
      atomically $ modifyTVar' ref $ \state -> state
        {hubEntries = M.adjust (finish message (result >>= turnResultValue)) ident (hubEntries state)}
      worker hub ident
  where
    finish message result entry
      | not (active entry) || (messageTicket <$> entryCurrent entry)/=Just (messageTicket message)=entry
      | otherwise=let completed=if entryPhase entry==Cancelling && not (entryExternal entry)
                                      then Left "Agent prompt cancelled." else fmap boundedValue result
                      results=M.insert (messageTicket message) (either (Left . boundedError) Right completed) (entryResults entry)
                  in appendEvent "message_finished" (Agent ident) (ticketValue (messageTicket message) completed)
                    entry {entryPhase=if entryCancelPending entry then Cancelling else restingPhase entry,entryCurrent=Nothing,entrySteerTurn=Nothing,entryResults=trimResults results}

turnResultValue :: ProviderTurnResult -> Either Text Value
turnResultValue (ProviderTurnCancelled _)=Left "Agent prompt cancelled."
turnResultValue (ProviderTurnResult text truncated reason)=Right (object ["text" .= text,"truncated" .= truncated,"stopReason" .= reason])

-- These operations are host-only: agent tools cannot change their controlling
-- user's settings or manufacture a human steering message.
configureAgent :: AgentHub -> AgentId -> Text -> Text -> IO (Either Text ())
configureAgent hub ident=configureAgentChecked hub ident Nothing

-- | Configure through the ordinary agent-control reservation, rejecting a
-- replaced connection or changed advertisement before any provider call.
configureAgentAt :: AgentHub -> AgentConfigRef -> Text -> Text -> IO (Either Text ())
configureAgentAt hub receipt=configureAgentChecked hub (agentConfigAgent receipt) (Just receipt)

configureAgentChecked :: AgentHub -> AgentId -> Maybe AgentConfigRef -> Text -> Text -> IO (Either Text ())
configureAgentChecked hub ident expected option value=fmap (fmap (const ())) $
  agentControl hub ident "configuration" Nothing validate (\_ driver->driverConfigure driver [(option,value)]) commit
  where
    validate entry=do
      unless (maybe True (==configurationRef entry) expected) (Left "Agent setting expired; reopen its choices.")
      unless (entryPhase entry==Idle && entryCurrent entry==Nothing && Q.null (entryQueue entry))
        (Left "Wait for the agent's replies and queued messages before changing settings.")
      unless (length [() | choice<-configChoices (entryCaps entry),configId choice==option,value `elem` map fst (configValues choice)]==1)
        (Left "This agent setting is not currently advertised by the provider.")
    commit caps=appendEvent "configured" Human (capabilitiesValue caps) . (\entry->entry {entryCaps=caps,entryCapsVersion=entryCapsVersion entry+1})

configurationRef :: Entry -> AgentConfigRef
configurationRef entry=AgentConfigRef (entryId entry) (entryEpoch entry) (entryCapsVersion entry) (entryCancelVersion entry)

-- | Capture a child Query target from the same phase test as message admission.
agentQueryTarget :: AgentHub -> AgentId -> IO (Either Text AgentConfigRef)
agentQueryTarget (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure $ do
    unless (not (hubClosed state)) (Left "Agent directory is closed.")
    entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
    maybe (Right (configurationRef entry)) Left (queryBlock (entryPhase entry))

queryBlock :: Phase -> Maybe Text
queryBlock phase=case phase of
  Idle->Nothing
  Running->Nothing
  Starting->Just "Agent is starting."
  Cancelling->Just "Agent is cancelling."
  Recovered->Just "Agent is disconnected."
  Ended->Just "Agent has ended."
  Failed->Just "Agent is offline."

-- | Read bounded public choices without task/history/private driver retention.
-- Call on a preparation worker when preparing a large choice list.
agentConfiguration :: AgentHub -> AgentId -> IO (Either Text (AgentConfigRef,[ConfigChoice]))
agentConfiguration (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure $ case M.lookup ident (hubEntries state) of
    Just entry | active entry,not (hubClosed state)->Right (configurationRef entry,configChoices (entryCaps entry))
    _->Left "Select a connected agent."

-- | Cheap current-incarnation inspection. Control adoption still validates
-- inside configureAgentAt's atomic reservation.
agentConfigurationCurrent :: AgentHub -> AgentConfigRef -> IO Bool
agentConfigurationCurrent (AgentHub _ _ ref) expected=do
  state<-readTVarIO ref
  pure $ case M.lookup (agentConfigAgent expected) (hubEntries state) of
    Just entry->not (hubClosed state) && active entry && configurationRef entry==expected
    _->False

-- | Host mailbox adoption must still belong to its live control reservation.
-- One control occupies the slot until its driver returns; cancellation retires
-- it before calling that driver, including the gap before mailbox publication.
agentControlPending :: AgentHub -> AgentId -> IO Bool
agentControlPending (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure $ case M.lookup ident (hubEntries state) of
    Just entry | active entry,not (hubClosed state),Just (_,kind,_)<-entryControl entry->kind/="cancelled"
    _->False

-- | Capture only the eligible turn, without choice or transcript payloads.
agentSteeringTurn :: AgentHub -> AgentId -> IO (Maybe ProviderTurnId)
agentSteeringTurn (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure (M.lookup ident (hubEntries state) >>= eligibleSteeringTurn state)

eligibleSteeringTurn :: HubState -> Entry -> Maybe ProviderTurnId
eligibleSteeringTurn state entry
  | not (hubClosed state),entryPhase entry==Running,supportsSteering (entryCaps entry),
    not (isJust (entryControl entry))=entrySteerTurn entry
  | otherwise=Nothing

steerAgent :: AgentHub -> AgentId -> Text -> IO (Either Text ())
steerAgent hub ident=steerAgentChecked hub ident Nothing

-- | The captured editor target must still be the same incarnation/configuration
-- at the ordinary control reservation. It grants no new actor authority.
steerAgentAt :: AgentHub -> AgentConfigRef -> ProviderTurnId -> Text -> IO (Either Text ())
steerAgentAt hub receipt turn=steerAgentChecked hub (agentConfigAgent receipt) (Just (receipt,turn))

steerAgentChecked :: AgentHub -> AgentId -> Maybe (AgentConfigRef,ProviderTurnId) -> Text -> IO (Either Text ())
steerAgentChecked hub ident expected text=do
  submission<-newProviderSubmission
  agentControl hub ident "steering" (Just submission) validate
    (\entry driver->case entrySteerTurn entry of
      Nothing->pure (Left "The agent has no active turn; use Enter to queue this message.")
      Just turn->driverSteer driver turn (HubMessage 0 Human text (entryParent entry==Nothing)) [] submission)
    (\_ entry->appendEvent "steered" Human (object ["text" .= text,"userSeat" .= (entryParent entry==Nothing)]) entry)
    `finally` retireProviderSubmission submission
  where
    validate entry=do
      unless (maybe True (\(receipt,turn)->configurationRef entry==receipt && entrySteerTurn entry==Just turn) expected)
        (Left "The original turn is no longer available for steering; the draft was kept.")
      unless (not (T.null (T.strip text)) && T.length text<=65536 && not (T.any (=='\0') text))
        (Left "Steering requires 1–65536 characters without NUL.")
      unless (supportsSteering (entryCaps entry)) (Left "This agent provider does not advertise steering support.")
      unless (entryPhase entry==Running && isJust (entrySteerTurn entry)) (Left "The agent has no active turn; use Enter to queue this message.")

agentControl :: AgentHub -> AgentId -> Text -> Maybe ProviderSubmission -> (Entry -> Either Text ())
  -> (Entry -> AgentDriver -> IO (Either Text a)) -> (a -> Entry -> Entry) -> IO (Either Text a)
agentControl (AgentHub _ _ ref) ident kind submission validate action commit=mask $ \restore->do
  reserved<-atomically $ do
    state<-readTVar ref
    case do
      entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
      unless (active entry && not (hubClosed state)) (Left "Select a connected agent.")
      unless (not (isJust (entryControl entry)) && entryPhase entry/=Cancelling) (Left "An agent operation is already pending.")
      validate entry
      driver<-maybe (Left "Agent provider is disconnected.") Right (entryDriver entry)
      pure (entry,driver) of
        Left err->pure (Left err)
        Right (entry,driver)->do
          let token=entryNextEvent entry
              next=appendEvent (kind<>"_requested") Human Null entry {entryControl=Just (token,kind,submission)}
          writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state)}
          pure (Right (token,entry,driver))
  case reserved of
    Left err->pure (Left err)
    Right (token,original,driver)->do
      let epoch=entryEpoch original
          release=atomically $ modifyTVar' ref $ \state->state {hubEntries=M.adjust
            (\entry->if entryEpoch entry==epoch && fmap (\(owner,_,_)->owner) (entryControl entry)==Just token
              then entry {entryControl=Nothing} else entry) ident (hubEntries state)}
      (do
        result<-restore (safeCall (action original driver))
        atomically $ do
          state<-readTVar ref
          case M.lookup ident (hubEntries state) of
            Just entry | active entry,entryEpoch entry==epoch,Just (owner,operation,_)<-entryControl entry,owner==token,operation==kind->do
              let apply value=let changed=commit value entry in if kind=="configuration" && entryCapsVersion entry/=entryCapsVersion original then changed {entryCaps=entryCaps entry} else changed
                  next=either (\err->appendEvent (kind<>"_failed") Human (String (boundedError err)) entry) apply result
              writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state)}
              pure result
            _->pure (Left "Agent operation ended or was cancelled.")) `finally` release

-- | Queue a message with authenticated author and derived user-seat attribution.
sendAgent :: AgentHub -> Actor -> AgentId -> Text -> IO (Either Text Int)
sendAgent hub actor ident=sendAgentChecked hub actor ident Nothing

-- | Admit into the same message queue only while the captured human editor
-- target is current. Direct messages retain their deliberate ID-based behavior.
sendAgentAt :: AgentHub -> Actor -> AgentConfigRef -> Text -> IO (Either Text Int)
sendAgentAt hub actor receipt=sendAgentChecked hub actor (agentConfigAgent receipt) (Just receipt)

sendAgentChecked :: AgentHub -> Actor -> AgentId -> Maybe AgentConfigRef -> Text -> IO (Either Text Int)
sendAgentChecked (AgentHub _ _ ref) actor ident expected body=atomically $ do
  state<-readTVar ref
  case prepare state of
    Left err->pure (Left err)
    Right entry->do
      let ticket=entryNextTicket entry
          owner=case entryParent entry of Nothing->Human; Just parent->Agent parent
          message=HubMessage ticket actor body (actor==owner)
          next=appendEvent "message_queued" actor (object ["ticket" .= ticket,"text" .= body,"userSeat" .= messageIsUserSeat message])
            entry {entryQueue=entryQueue entry Q.|> message,entryNextTicket=ticket+1}
      writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state)}
      pure (Right ticket)
  where prepare state=do
          validActor actor state
          entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
          unless (maybe True (==configurationRef entry) expected) (Left "Agent target expired; submit to its current editor.")
          unless (isNothing (queryBlock (entryPhase entry))) (Left "Agent is not accepting messages.")
          unless (Q.length (entryQueue entry)<32) (Left "Agent message queue is full.")
          unless (not (T.null (T.strip body)) && T.length body<=65536 && not (T.any (=='\0') body)) (Left "Message must contain 1–65536 characters without NUL.")
          pure entry

-- | Wait for a ticket within a deadline without cancelling ongoing work on timeout.
waitAgent :: AgentHub -> Actor -> AgentId -> Int -> Int -> IO (Either Text Value)
waitAgent (AgentHub _ _ ref) actor ident ticket milliseconds
  | milliseconds<0 || milliseconds>60000=pure (Left "Wait timeout must be 0–60000 milliseconds.")
  | otherwise=do
      result<-if milliseconds==0 then atomically (inspect False) >>= pure . Just else timeout (milliseconds*1000) (atomically (inspect True))
      pure (fromMaybe (Right (object ["status" .= ("running"::Text),"ticket" .= ticket])) result)
  where
    inspect blocking=do
      state<-readTVar ref
      case validActor actor state >> maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state)) of
        Left err->pure (Left err)
        Right entry->case M.lookup ticket (entryResults entry) of
          Just result->pure (Right (ticketValue ticket result))
          Nothing | ticket<1 || ticket>=entryNextTicket entry->pure (Left "Unknown message ticket.")
                  | any ((==ticket).messageTicket) (toList (entryQueue entry)) || maybe False ((==ticket).messageTicket) (entryCurrent entry)->
                      if blocking then retry else pure (Right (object ["status" .= ("running"::Text),"ticket" .= ticket]))
                  | otherwise->pure (Left "Message result is no longer retained; inspect history.")

renameAgent :: AgentHub -> Actor -> AgentId -> Text -> IO (Either Text ())
renameAgent hub actor ident=renameWithName hub actor ident Nothing

-- | Commit a human form only while the name it displayed is still current.
renameAgentIfNamed :: AgentHub -> AgentId -> Text -> Text -> IO (Either Text ())
renameAgentIfNamed hub ident original=renameWithName hub Human ident (Just original)

renameWithName :: AgentHub -> Actor -> AgentId -> Maybe Text -> Text -> IO (Either Text ())
renameWithName (AgentHub _ _ ref) actor ident expected raw=atomically $ do
  state<-readTVar ref
  case do validActor actor state
          name<-validateName raw
          entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
          unless (maybe True (==spawnName (entrySpec entry)) expected) (Left "Agent name changed; reopen Rename.")
          unless (nameFree (Just ident) name state) (Left "An agent already has that name.")
          pure (entry,name) of
    Left err->pure (Left err)
    Right (entry,name)->do
      let next=appendEvent "renamed" actor (object ["previousName" .= spawnName (entrySpec entry),"name" .= name]) entry {entrySpec=(entrySpec entry) {spawnName=name}}
      writeTVar ref $! state {hubEntries=M.insert ident next (hubEntries state)}
      pure (Right ())

-- Human permission can authorize a tool call, but an agent can never use this
-- API to become its parent or terminate an ancestor's user seat.
controls :: Actor -> AgentId -> HubState -> Bool
controls Human _ _=True
controls (Agent caller) target state=walk target
  where walk ident=case M.lookup ident (hubEntries state) >>= entryParent of
          Nothing->False
          Just parent->parent==caller || walk parent

cancelAgent :: AgentHub -> Actor -> AgentId -> IO (Either Text ())
cancelAgent (AgentHub _ _ ref) actor ident = mask $ \restore -> do
  result <- atomically $ do
    state <- readTVar ref
    case authorized state of
      Left err -> pure (Left err)
      Right entry
        | entryPhase entry == Cancelling -> pure (Right Nothing)
        | otherwise -> do
            retired<-retireControls entry
            let next = cancelPending (not (entryExternal entry)) "Agent prompt cancelled." retired
                  {entryPhase = Cancelling, entryCancelPending = True}
            writeTVar ref $! state
              {hubEntries = M.insert ident (appendEvent "cancelled" actor Null next) (hubEntries state)}
            pure (Right (Just (mapM_ driverCancel (entryDriver entry))))
  case result of
    Left err -> pure (Left err)
    Right Nothing -> pure (Right ())
    Right (Just stop) -> restore (safeCall (stop >> pure (Right ()))) `finally` settled
  where
    authorized state = do
      validActor actor state
      unless (controls actor ident state) (Left "Only the human or an ancestor can cancel this agent.")
      entry <- maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
      unless (entryPhase entry `elem` [Idle, Running, Cancelling]) (Left "Agent is not running.")
      pure entry
    -- Both cancellation IO and the current delivery must finish before reuse.
    settled = atomically $ modifyTVar' ref $ \state -> state
      {hubEntries = M.adjust release ident (hubEntries state)}
    release entry
      | entryPhase entry == Cancelling = entry
          {entryCancelPending = False, entryPhase = if entryCurrent entry == Nothing then restingPhase entry else Cancelling}
      | otherwise = entry

endAgent :: AgentHub -> Actor -> AgentId -> IO (Either Text ())
endAgent (AgentHub _ _ ref) actor ident=do
  result<-atomically $ do
    state<-readTVar ref
    case validActor actor state >> (unless (M.member ident (hubEntries state)) (Left "Unknown agent.")) >>
         unless (controls actor ident state) (Left "Only the human or an ancestor can end this agent.") of
      Left err->pure (Left err)
      Right ()->do
        let ending entry=entryId entry==ident || controls (Agent ident) (entryId entry) state
            drivers=[driver | entry<-M.elems (hubEntries state),ending entry,Just driver<-[entryDriver entry]]
            stop entry | ending entry=appendEvent "ended" actor Null (cancelPending True "Agent session ended." entry) {entryPhase=Ended,entryCurrent=Nothing,entrySteerTurn=Nothing,entryDriver=Nothing,entryControl=Nothing,entryUsage=Nothing}
                       | otherwise=entry
        forM_ (filter ending (M.elems (hubEntries state))) retireControlSubmission
        writeTVar ref $! state {hubEntries=M.map stop (hubEntries state)}
        pure (Right drivers)
  case result of Left err->pure (Left err); Right drivers->mapM_ stopQuiet drivers >> pure (Right ())

closeAgentHub :: AgentHub -> IO ()
closeAgentHub hub@(AgentHub _ _ ref)=do
  atomically (modifyTVar' ref (\state->state {hubClosed=True}))
  state<-readTVarIO ref
  forM_ [entryId entry | entry<-M.elems (hubEntries state),entryParent entry==Nothing] (\ident->void (endAgent hub Human ident))

cancelPending :: Bool -> Text -> Entry -> Entry
cancelPending includeCurrent reason entry=entry {entryQueue=Q.empty,entryResults=trimResults (foldr
  (\message->M.insert (messageTicket message) (Left reason)) (entryResults entry) discarded)}
  where discarded=toList (entryQueue entry)++if includeCurrent then maybe [] pure (entryCurrent entry) else []

trimResults :: M.Map Int (Either Text Value) -> M.Map Int (Either Text Value)
trimResults entries=trim (sum (map size (M.elems entries))) entries
  where size :: Either Text Value -> Int
        size=fromIntegral . BL.length . encode . either String id
        trim bytes results | M.size results<=256 && bytes<=4*1024*1024=results
                           | otherwise=case M.minView results of Nothing->results; Just (value,rest)->trim (bytes-size value) rest

ticketValue :: Int -> Either Text Value -> Value
ticketValue ticket result=object (["ticket" .= ticket,"status" .= (either (\reason->if reason `elem` ["Agent prompt cancelled.","Agent session ended."] then "cancelled" else "failed") (const "completed") result::Text)]++either (\err->["error" .= boundedError err]) (\value->["result" .= boundedValue value]) result)

-- | Read immutable directory fields on the preparation worker. Rendering never
-- scans the hub or compares its histories.
agentSummaries :: AgentHub -> IO [AgentSummary]
agentSummaries (AgentHub _ _ ref)=do
  state<-readTVarIO ref
  pure (map entrySummary (M.elems (hubEntries state)))

-- | /O(log n)/. Read the same small projection for one exact identity. This
-- trusted host read never constructs task/history JSON to obtain a row label.
agentSummary :: AgentHub -> AgentId -> IO (Either Text AgentSummary)
agentSummary (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure (maybe (Left "Unknown agent.") (Right . entrySummary) (M.lookup ident (hubEntries state)))

entrySummary :: Entry -> AgentSummary
entrySummary entry=AgentSummary (entryId entry) (spawnName (entrySpec entry)) (entryParent entry) (entryStatus entry)
  (available "model") (available "thought_level")
  where available category=active entry && any ((==category).configCategory) (configChoices (entryCaps entry))

entryStatus :: Entry -> Text
entryStatus entry=maybe (T.toLower (T.pack (show (entryPhase entry)))) (\(_,kind,_)->if kind=="configuration" then "configuring" else if kind=="cancelled" then "cancelling" else "running") (entryControl entry)

-- | Human-facing directory rows carry no workspace paths or provider session
-- keys. Command admission checks the current state separately.
agentDirectoryRows :: AgentHub -> IO [AgentDirectoryRow]
agentDirectoryRows (AgentHub _ _ ref)=do
  state<-readTVarIO ref
  pure (map (directoryRow state) (M.elems (hubEntries state)))

agentDirectoryRow :: AgentHub -> AgentId -> IO (Maybe AgentDirectoryRow)
agentDirectoryRow (AgentHub _ _ ref) ident=do
  state<-readTVarIO ref
  pure (directoryRow state <$> M.lookup ident (hubEntries state))

directoryRow :: HubState -> Entry -> AgentDirectoryRow
directoryRow state entry=AgentDirectoryRow (entryId entry) (spawnName (entrySpec entry))
  (entryStatus entry) (entryParentName state entry) (entryCanReconnect entry)

entryCanReconnect :: Entry -> Bool
entryCanReconnect entry=entryPhase entry==Recovered && not (entryExternal entry) &&
  isJust (entryKey entry) && supportsResume (entryCaps entry)

-- | Admit a prepared history for this incarnation even after it stops.
agentHistoryOwnerCurrent :: AgentHub -> AgentHistoryRef -> IO Bool
agentHistoryOwnerCurrent (AgentHub _ _ ref) (AgentHistoryRef ident epoch)=do
  state<-readTVarIO ref
  pure (not (hubClosed state) && maybe False ((==epoch).entryEpoch) (M.lookup ident (hubEntries state)))

-- | Snapshot display data and borrow the recent public suffix only when the
-- caller's history key has changed. Public status/page authorization is the
-- same; the internal view does not serialize events to calculate page sizes.
agentConversationView :: AgentHub -> Actor -> AgentId -> Maybe AgentConversationHistory -> IO (Either Text AgentConversationView)
agentConversationView (AgentHub _ _ ref) actor ident previous=do
  state<-readTVarIO ref
  pure $ do
    validActor actor state
    entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
    let phase=entryPhase entry
        live=phase `elem` [Idle,Running,Cancelling]
        history=AgentConversationHistory (AgentHistoryRef ident (entryEpoch entry)) (spawnName (entrySpec entry))
          (entryParentName state entry) (entryStatus entry) (entryNextEvent entry)
        recent
          | previous==Just history=Nothing
          | otherwise=let suffix=recentConversationHistory (entryNextEvent entry) (entryHistory entry)
                      in suffix `seq` Just suffix
    pure AgentConversationView
      { agentViewHistory=history,agentViewRecentEvents=recent
      , agentViewHistoryOmitted=entryNextEvent entry>101 || entryDropped entry>0
      , agentViewChoices=configChoices (entryCaps entry)
      , agentViewUsage=if live then entryUsage entry else Nothing,agentViewQueued=Q.length (entryQueue entry)
      , agentViewQueryBlock=queryBlock phase,agentViewCanReconnect=entryCanReconnect entry
      , agentViewCanSteer=isJust (eligibleSteeringTurn state entry)
      , agentViewBusy=phase `elem` [Starting,Running,Cancelling] || isJust (entryControl entry)
      , agentViewLive=live }

-- Preserve the old exclusive ordinal cursor. A restored history can contain
-- gaps, so taking the last hundred retained entries alone is insufficient.
recentConversationHistory :: Int -> Q.Seq HistoryEvent -> Q.Seq HistoryEvent
recentConversationHistory next events=
  Q.dropWhileL ((<= max 0 (next-101)) . historyIndex) (Q.drop (max 0 (Q.length events-100)) events)

listAgents :: AgentHub -> Actor -> IO (Either Text Value)
listAgents (AgentHub _ _ ref) actor=atomically $ do
  state<-readTVar ref
  let limits=hubLastLimits state
  pure $ validActor actor state >> Right (object ["agents" .= map (entryValue state) (M.elems (hubEntries state)),"totalActiveLimit" .= totalActiveAgents limits,"directSubagentLimit" .= directSubagents limits])
statusAgent :: AgentHub -> Actor -> AgentId -> IO (Either Text Value)
statusAgent (AgentHub _ _ ref) actor ident=atomically $ do
  state<-readTVar ref
  pure $ validActor actor state >> maybe (Left "Unknown agent.") (Right . entryValue state) (M.lookup ident (hubEntries state))
entryValue :: HubState -> Entry -> Value
entryValue state entry=object ["id" .= agentIdText (entryId entry),"name" .= spawnName spec,"task" .= T.take 2048 (spawnTask spec),"taskTruncated" .= (T.length (spawnTask spec)>2048),
  "parentId" .= fmap agentIdText (entryParent entry),"parentName" .= entryParentName state entry,
  "workspace" .= workspaceValue (spawnWorkspace spec),"status" .= entryStatus entry,"cwd" .= spawnDirectory spec,"queued" .= Q.length (entryQueue entry),
  "currentTicket" .= fmap messageTicket (entryCurrent entry),"contextUsage" .= fmap (\(used,size)->object ["used" .= used,"size" .= size]) (entryUsage entry),"capabilities" .= capabilitiesValue (entryCaps entry),
  "reconnectable" .= entryCanReconnect entry,"historyDropped" .= entryDropped entry,"nextEvent" .= entryNextEvent entry,"humanSeat" .= (entryParent entry==Nothing)]
  where spec=entrySpec entry

entryParentName :: HubState -> Entry -> Maybe Text
entryParentName state entry=spawnName . entrySpec <$> (entryParent entry >>= (`M.lookup` hubEntries state))
workspaceValue :: Workspace -> Value
workspaceValue Shared=object ["mode" .= ("shared"::Text)]
workspaceValue (Worktree ref branch name)=object ["mode" .= ("worktree"::Text),"ref" .= ref,"branch" .= branch,"name" .= name]

capabilitiesValue :: Capabilities -> Value
capabilitiesValue caps=object ["fork" .= supportsFork caps,"resume" .= supportsResume caps,"steering" .= supportsSteering caps,"configOptions" .=
  [object ["name" .= (if configCategory choice=="model" then "Model" else "Reasoning effort"::Text),"id" .= configId choice,"type" .= ("select"::Text),"category" .= configCategory choice,"currentValue" .= configCurrent choice,
    "options" .= [object ["value" .= value,"name" .= label] | (value,label)<-configValues choice]] | choice<-configChoices caps]]
-- The checkpoint stores host capabilities, not ACP initialize/config replies.
capabilitiesParser :: Value -> Parser Capabilities
capabilitiesParser=withObject "capabilities" $ \o->do
  choices<-o .: "configOptions"
  unless (length choices<=128) (fail "Too many configuration choices")
  Capabilities <$> o .: "fork" <*> o .: "resume" <*> o .: "steering" <*> mapM choice choices
  where
    small value=if not (T.null value) && T.length value<=4096 then pure value else fail "Invalid configuration text"
    choice=withObject "configuration choice" $ \o->do
      ident<-o .: "id" >>= small
      category<-o .: "category" >>= small
      current<-o .: "currentValue" >>= small
      options<-o .: "options"
      unless (not (null options) && length options<=512) (fail "Invalid configuration choices")
      ConfigChoice ident category current <$> mapM option options
    option=withObject "configuration value" $ \o->(,) <$> (o .: "value" >>= small) <*> (o .: "name" >>= small)

-- Lifecycle is a typed host event, never inferred from provider display text.
recordDriverEvent :: AgentHub -> AgentId -> Int -> DriverEvent -> IO ()
recordDriverEvent (AgentHub _ _ ref) ident epoch event=atomically $ do
  state<-readTVar ref
  forM_ (M.lookup ident (hubEntries state)) $ \entry->
    if active entry && entryEpoch entry==epoch then do
      case event of ProviderClosed->retireControlSubmission entry; _->pure ()
      writeTVar ref $! state {hubEntries=M.insert ident (update entry) (hubEntries state)}
    else pure ()
  where
    update entry=case event of
      ProviderUpdate kind detail -> appendEvent (T.take 128 kind) (Agent ident) detail entry
      ProviderCapabilities caps -> appendEvent "configuration" (Agent ident) (capabilitiesValue caps) entry {entryCaps=caps,entryCapsVersion=entryCapsVersion entry+1}
      ProviderUsage used size | used>=0 && size>0 && max used size<=1000000000000000 -> entry {entryUsage=Just (used,size)}
                             | otherwise -> entry
      ProviderClosed -> appendEvent "provider_closed" (Agent ident) Null
        (cancelPending True "Agent provider disconnected." entry)
          {entryPhase=Failed,entryCurrent=Nothing,entrySteerTurn=Nothing,entryCancelPending=False,entryControl=Nothing,entryUsage=Nothing}

recordAgentEvent :: AgentHub -> AgentId -> Text -> Value -> IO ()
recordAgentEvent (AgentHub _ _ ref) ident kind value=atomically $ modifyTVar' ref $ \state->state {hubEntries=M.adjust
  (\entry->if active entry then appendEvent (T.take 128 kind) (Agent ident) value entry else entry) ident (hubEntries state)}
appendEvent :: Text -> Actor -> Value -> Entry -> Entry
appendEvent kind author value entry=trim entry {entryHistory=entryHistory entry Q.|> event,entryHistoryBytes=entryHistoryBytes entry+size,entryNextEvent=entryNextEvent entry+1}
  where event=HistoryEvent (entryNextEvent entry) kind author (boundedValue value)
        size=eventSize event
        trim current | Q.length (entryHistory current)>1024 || entryHistoryBytes current>4*1024*1024=case Q.viewl (entryHistory current) of
                old Q.:< rest->trim current {entryHistory=rest,entryHistoryBytes=entryHistoryBytes current-eventSize old,entryDropped=entryDropped current+1}
                _->current
                     | otherwise=current

eventSize :: HistoryEvent -> Int
eventSize=fromIntegral . BL.length . encode
boundedValue :: Value -> Value
boundedValue value=if BL.length (BL.take ((1024*1024-4096)+1) (encode value))<=1024*1024-4096 then value else object ["truncated" .= True,"message" .= ("Event exceeds the 1 MiB history record limit."::Text)]
boundedError :: Text -> Text
boundedError=T.take 4096

-- | Read retained public events after an exclusive index. Actor admission,
-- retention and byte/count limits are the same for typed and MCP consumers.
historyAgent :: AgentHub -> Actor -> AgentId -> Int -> Int -> IO (Either Text HistoryPage)
historyAgent hub actor ident after count=readHistory hub actor ident after count Nothing
-- | Read the same bounded page filtered by a case-insensitive literal match in
-- the public JSON event representation. The cursor still names original events.
searchAgentHistory :: AgentHub -> Actor -> AgentId -> Text -> Int -> Int -> IO (Either Text HistoryPage)
searchAgentHistory hub actor ident needle after count
  | T.null needle || T.length needle>4096=pure (Left "History search requires 1–4096 literal characters.")
  | otherwise=readHistory hub actor ident after count (Just (T.toCaseFold needle))
readHistory :: AgentHub -> Actor -> AgentId -> Int -> Int -> Maybe Text -> IO (Either Text HistoryPage)
readHistory (AgentHub _ _ ref) actor ident after count needle
  | after<0 || count<1 || count>100=pure (Left "History offset must be nonnegative and count must be 1–100.")
  | otherwise=atomically $ do
      state<-readTVar ref
      pure $ do
        validActor actor state
        entry<-maybe (Left "Unknown agent.") Right (M.lookup ident (hubEntries state))
        let matches=[event | event@(HistoryEvent index _ _ _)<-toList (entryHistory entry),index>after,maybe True (\query->query `T.isInfixOf` T.toCaseFold (jsonText (toJSON event))) needle]
            chosen=takeBytes (1024*1024) (take count matches)
        pure (HistoryPage chosen (entryDropped entry) (length matches>length chosen)
          (case reverse chosen of HistoryEvent index _ _ _:_->index; _->after))

takeBytes :: Int -> [HistoryEvent] -> [HistoryEvent]
takeBytes _ []=[]
takeBytes remaining (event:rest) | eventSize event<=remaining=event:takeBytes (remaining-eventSize event) rest
                                 | otherwise=[]

jsonText :: Value -> Text
jsonText=TE.decodeUtf8 . BL.toStrict . encode

safeCall :: IO (Either Text a) -> IO (Either Text a)
safeCall action=do
  result<-try action
  case result of
    Right value->pure value
    Left (err::SomeException)->case fromException err::Maybe SomeAsyncException of
      Just async->throwIO async
      Nothing->pure (Left "Agent provider operation failed.")
stopQuiet :: AgentDriver -> IO ()
stopQuiet driver=void (safeCall (driverStop driver >> pure (Right ())))

-- | Capture private recovery state, including provider resume keys.
-- Never return this snapshot through public tools.
snapshotHub :: AgentHub -> IO Value
snapshotHub (AgentHub _ _ ref)=do
  state<-readTVarIO ref
  pure (object ["schemaVersion" .= (1::Int),"nextId" .= hubNextId state,"agents" .= map persistEntry (M.elems (hubEntries state))])
  where persistEntry entry=object ["id" .= agentIdText (entryId entry),"parent" .= fmap agentIdText (entryParent entry),"name" .= spawnName (entrySpec entry),
          "workspace" .= workspaceValue (spawnWorkspace (entrySpec entry)),"task" .= spawnTask (entrySpec entry),"cwd" .= spawnDirectory (entrySpec entry),"model" .= spawnModel (entrySpec entry),"effort" .= spawnEffort (entrySpec entry),
          "ended" .= (entryPhase entry==Ended),"sessionKey" .= entryKey entry,"capabilities" .= capabilitiesValue (entryCaps entry),"external" .= entryExternal entry,
          "nextTicket" .= entryNextTicket entry,"nextEvent" .= entryNextEvent entry,"dropped" .= entryDropped entry,"history" .= toList (entryHistory entry)]

-- | Restore records without starting providers or replaying pending message queues.
restoreHub :: HubLimits -> StartProvider -> Value -> IO (Either Text AgentHub)
restoreHub limits _ _ | Left err<-checkedLimits limits=pure (Left err)
restoreHub limits launcher value=case parseEither persisted value of
  Left _->pure (Left "Invalid agent directory checkpoint.")
  Right state->do
    hub@(AgentHub _ _ ref)<-newAgentHub limits launcher
    atomically (writeTVar ref $! state)
    pure (Right hub)
  where
    persisted=withObject "agent directory" $ \o->do
      version<-o .: "schemaVersion"; unless (version==(1::Int)) (fail "Version")
      next<-o .: "nextId"; unless (next>0 && next<=1000000000) (fail "ID")
      values<-o .: "agents"; unless (length values<=1024) (fail "Count")
      entries<-mapM entryParser values
      let directory=M.fromList [(entryId entry,entry) | entry<-entries]
          validParent entry=case entryParent entry of Nothing->True; Just parent->idNumber parent<idNumber (entryId entry) && M.member parent directory
      unless (M.size directory==length entries && all validParent entries && all ((<next).idNumber.entryId) entries &&
        M.size (M.fromList [(T.toCaseFold (spawnName (entrySpec entry)),()) | entry<-entries])==length entries) (fail "Duplicate or invalid identity")
      pure (HubState directory next False limits)
    entryParser=withObject "agent" $ \o->do
      ident<-o .: "id" >>= parseId
      parent<-o .: "parent" >>= traverse parseId
      spec<-SpawnSpec <$> o .: "name" <*> o .: "task" <*> o .: "cwd" <*> (o .: "workspace" >>= workspaceParser) <*> pure Fresh <*> o .: "model" <*> o .: "effort"
      checked<-either (fail.T.unpack) pure (validateSpec spec)
      key<-o .: "sessionKey"; unless (maybe True (\t->not (T.null t) && T.length t<=65536) key) (fail "Key")
      external<-o .: "external"
      ended<-o .: "ended"
      caps<-o .: "capabilities" >>= capabilitiesParser
      ticket<-o .: "nextTicket"; index<-o .: "nextEvent"; dropped<-o .: "dropped"
      unless (ticket>0 && ticket<=1000000000 && index>0 && index<=1000000000 && dropped>=0 && dropped<index) (fail "Counters")
      history<-o .: "history" >>= mapM eventParser
      unless (length history<=1024 && sum (map eventSize history)<=4*1024*1024 && strictlyIncreasing [n | HistoryEvent n _ _ _<-history] && all (\(HistoryEvent n _ _ _)->n>0 && n<index) history) (fail "History")
      pure (Entry ident parent checked (if ended then Ended else Recovered) Nothing key caps Q.empty Nothing M.empty ticket (Q.fromList history) (sum (map eventSize history)) index dropped external False False Nothing Nothing 0 0 0 Nothing)
    eventParser=withObject "event" $ \o->HistoryEvent <$> o .: "index" <*> (o .: "kind" >>= shortText) <*> (o .: "author" >>= actorParser) <*> o .: "detail"
    actorParser=withObject "actor" $ \o->do
      kind<-o .: "kind"::Parser Text
      case kind of "human"->pure Human; "agent"->Agent <$> (o .: "id" >>= parseId); _->fail "Actor"
    parseId text=case T.stripPrefix "agent-" text >>= readMaybe . T.unpack of
      Just n | n>0 && n<=1000000000 && text=="agent-"<>T.pack (show (n::Int))->pure (AgentId text)
      _->fail "ID"
    idNumber (AgentId text)=fromMaybe 0 (readMaybe (T.unpack (T.drop 6 text))::Maybe Int)
    workspaceParser=withObject "workspace" $ \o->do
      mode<-o .: "mode"::Parser Text
      case mode of "shared"->pure Shared; "worktree"->Worktree <$> o .: "ref" <*> o .: "branch" <*> o .: "name"; _->fail "Workspace"
    shortText text=if T.length text<=128 then pure text else fail "Text"
    strictlyIncreasing xs=and (zipWith (<) xs (drop 1 xs))

-- Preserve the live policy reader after restoration as well as at first launch.
restoreHubWithLimits :: (FilePath -> IO (Either Text HubLimits)) -> StartProvider -> Value -> IO (Either Text AgentHub)
restoreHubWithLimits reader launcher value=do
  restored<-restoreHub (HubLimits 8 4) launcher value
  case restored of
    Left err->pure (Left err)
    Right (AgentHub _ _ ref)->do
      state<-readTVarIO ref
      let directory=case [spawnDirectory (entrySpec entry) | entry<-M.elems (hubEntries state),entryParent entry==Nothing] of path:_->path; _->"."
      loaded<-safeCall (reader directory)
      case loaded >>= checkedLimits of
        Left err->pure (Left err)
        Right limits->do
          atomically (modifyTVar' ref (\current->current {hubLastLimits=limits}))
          pure (Right (AgentHub reader launcher ref))
