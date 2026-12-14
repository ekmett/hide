-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : AgentIntegrationCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module AgentIntegrationCheck (checks, fixture) where

import AgentHubCheck (completedTurn,emptyTurnResult)
import Hide.Plugin.Agent (ProviderEndpoint(..),ProviderHost(..),ProviderKind(..))
import qualified Hide.Plugin.Provider as Provider
import qualified Hide.Plugin.ConversationSession as Session
import qualified Hide.Plugin.Session as ProviderPlugin
import qualified Hide.AgentUI
import Control.Concurrent (threadDelay)
import Control.Exception (bracket,evaluate)
import Hide.Plugin.Transcript (AgentHistory(..),Record(..),RecordContent(..),BodyItemId(..),ConversationPresenter(..),PrimaryUpdate(..),PrimaryContent(..),PrimarySpeaker(..),emptyPrimaryTranscript,primaryTranscriptStarted,appendPrimaryUpdate,primaryTranscriptRecords)
import Control.Monad (forM_,unless)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment
import System.FilePath ((</>))
import System.IO (hClose,openTempFile)
import System.Timeout (timeout)
import System.Mem.StableName (makeStableName)
import GHC.Stack (HasCallStack,callStack,prettyCallStack)
import qualified Hide.AgentTranscript as AgentTranscript
import qualified Hide.ConversationInput as ConversationInput
import EditorFixture (questionReply,agentSettingsReply)
import Hide.Conversation
import Hide.TextPresentation (TextPresentation,withTextPresentation,textPresentationEffects,tickTextPresentation)
import qualified Hide.Consoles as C
import qualified Hide.AgentRuntime as AR
import qualified Hide.AgentHub as AH
import Hide.GuestAccess (guestKeyboardAllowed,guestCommandAllowed,sanitizedBuffer,sanitizedPreparedContent,guestTransitionAllowed)
import qualified Data.Map.Strict as M
import Data.IORef
import Hide.Buffer (bufferLength, contents,newBuffer,contentSlice,contentLength,Selection(..))
import Hide.AgentSidebarTypes (DirectoryRequest(ShowAgent,ConfigureAgent))
import Hide.Recovery (writeCheckpoint,readCheckpoint,checkpointKey)
import Hide.BufferReadServices (windowPage)
import qualified Hide.Plugin.WindowRead as WR
import qualified Hide.BufferTools as BufferTools
import Hide.Plugin.Command (codecEncode)
import Hide.BufferReads (windowReadTarget,captureWindow)
import qualified Hide.Font as Font
import Hide.ScreenCapture (capture)
import Hide.Session
import Hide.Model
import qualified Hide.Plugin.Window as W
import Hide.Plugin.BufferHost (captureVersion,versionCurrent)

-- Public reducers preserve event identity across streamed chunks and updates.
transcriptChecks :: IO ()
transcriptChecks=do
  let output n text=AH.HistoryEvent n "output" AH.Human (object ["text" .= (text::T.Text)])
      tool n detail=AH.HistoryEvent n "tool" AH.Human detail
      records=AgentTranscript.presentHistory (AgentHistory "Worker" "idle" 8
        [output 1 "first",output 2 " second"
        ,tool 3 (object ["toolCallId" .= ("call"::T.Text),"title" .= ("Read"::T.Text),"status" .= ("pending"::T.Text)])
        ,tool 4 (object ["toolCallId" .= ("call"::T.Text),"title" .= Null,"status" .= ("completed"::T.Text)])])
  ensure "streamed records keep item identity and advance revision" (case records of
    [_,Record (BodyItemId 1) 2 (Reply "Agent" "Worker\n\nfirst second"),Record (BodyItemId 3) 4 (Activity "call" value updates)]->
      field "title" value==Just ("Read"::T.Text) && field "status" value==Just ("completed"::T.Text) && length updates==2
    _->False)
  let update n content=PrimaryUpdate (BodyItemId n) n content
      append n content=appendPrimaryUpdate AgentTranscript.presentPrimary (update n content)
      deferred=appendPrimaryUpdate (\_ _->error "primary presenter evaluated during source construction")
        (update 0 (PrimaryMessage UserSpeaker "question")) emptyPrimaryTranscript
      asked=append 0 (PrimaryMessage UserSpeaker "question") emptyPrimaryTranscript
      begun=append 1 (PrimaryChunk AssistantSpeaker "first") asked
      streamed=append 2 (PrimaryChunk AssistantSpeaker " second") begun
      requested=append 3 (PrimaryTool (object ["toolCallId" .= ("call"::T.Text),"title" .= ("Read"::T.Text),"status" .= ("pending"::T.Text)])) streamed
      completed=append 4 (PrimaryTool (object ["toolCallId" .= ("call"::T.Text),"title" .= Null,"status" .= ("completed"::T.Text)])) requested
  ensure "primary source admission does not evaluate its presenter"
    (not (primaryTranscriptStarted emptyPrimaryTranscript) && primaryTranscriptStarted deferred)
  begunNames<-mapM recordIdentity (primaryTranscriptRecords begun)
  streamedNames<-mapM recordIdentity (primaryTranscriptRecords streamed)
  requestedNames<-mapM recordIdentity (primaryTranscriptRecords requested)
  completedNames<-mapM recordIdentity (primaryTranscriptRecords completed)
  ensure "streaming preserves the unchanged primary message object" (case (begunNames,streamedNames) of
    ([question,_],[sameQuestion,_])->question==sameQuestion
    _->False)
  ensure "a tool update preserves unchanged primary reply objects" (case (requestedNames,completedNames) of
    ([question,reply,_],[sameQuestion,sameReply,_])->question==sameQuestion && reply==sameReply
    _->False)
  repeatedNames<-mapM recordIdentity (primaryTranscriptRecords completed)
  ensure "primary worker resolution shares its completed record objects" (repeatedNames==completedNames)
  ensure "primary reduction retains exact streamed text and ordered tool updates" (case primaryTranscriptRecords completed of
    [Record (BodyItemId 0) 0 (Reply "You" "question"),Record (BodyItemId 1) 2 (Reply "Agent" "first second"),Record (BodyItemId 3) 4 (Activity "call" value updates)]->
      field "title" value==Just ("Read"::T.Text) && field "status" value==Just ("completed"::T.Text) && length updates==2
    _->False)
  where
    ensure label ok=unless ok (fail label)
    recordIdentity record=do
      evaluated<-evaluate record
      makeStableName $! evaluated

checks :: IO ()
checks=bracket temporary removePathForcibly $ \root ->
  environment "XDG_CONFIG_HOME" (Just (root </> "config")) $
  environment "XDG_DATA_HOME" (Just (root </> "data")) $
  environment "THC_EDIT_SESSION" Nothing $ do
    transcriptChecks
    let config=root </> "config" </> "thc-edit"
        script=root </> "provider.py"
    createDirectoryIfMissing True config
    font<-Font.loadFont
    writeFile script fixture
    BL.writeFile (config </> "agents.json") (encode (object ["executable" .= ("python3"::T.Text),"arguments" .= [script]]))
    let unprepared=ConversationPresenter
          { primaryTranscript= \_ _->error "primary presenter evaluated during owner capture"
          , agentHistory= \_->error "child presenter evaluated during owner capture" }
    C.withConsoles $ \consoles->withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just unprepared) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \conversation->do
      let hub=AR.agentHub (conversationAgents conversation)
          caps=AH.Capabilities False False False []
      child<-AH.registerAgent hub "Unprepared" root
        (AH.AgentDriver root "" caps (\_->pure (Right caps)) (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult))) (pure ()) (pure ()) (\_ _ _ _->pure (Left "unsupported"))) >>= right
      (_,shown)<-conversationEffects conversation (\d _->pure (False,d)) (initialDesktop (80,25)) [AgentSidebarAction (ShowAgent child)]
      captured<-tickConversation conversation shown
      ensure "owner captures child source without running its presenter"
        (maybe False (maybe False (const True) . conversationSource) (M.lookup (AH.agentIdText child) (conversationViews captured)))
      (_,accepted)<-conversationEffects conversation (\d _->pure (False,d)) captured
        [AgentAction "show" [],AgentAction "send" ["","capture primary prompt","false","false","false"]]
      primaryCaptured<-tickConversation conversation accepted
      requests<-conversationBodyRequests conversation primaryCaptured
      ensure "owner captures an accepted primary update without running its presenter"
        (not (null requests) && maybe False (maybe False (const True) . conversationSource) (M.lookup "" (conversationViews primaryCaptured)))
    record<-newSessionRecord Nothing ["--",root]
    rememberSession record
    granted<-newIORef []
    disconnectPrimary<-newIORef (pure ())
    childPermissionReply<-newIORef Nothing
    let observe acquire kind owner launch endpoints context host request emit=do
          let tokens=[T.pack value | server<-endpoints,(name,value)<-Provider.environment (endpointLaunch server),name=="THC_EDIT_MCP_TOKEN"]
          modifyIORef' granted (++tokens)
          case kind of
            PrimaryProvider->do
              writeIORef disconnectPrimary (emit AH.ProviderClosed)
              acquire kind owner launch endpoints context host request emit
            ChildProvider->
              let trackPermission permission=do
                    reply<-providerPermission host permission
                    writeIORef childPermissionReply (Just reply)
                    pure reply
              in acquire kind owner launch endpoints context host {providerPermission=trackPermission} request emit
    environment "THC_EDIT_SESSION" (Just (sessionId record)) $ C.withConsoles $ \consoles ->
      withConversationAt (observe <$> ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \conversation -> withTextPresentation $ \presentation->do
      let agents=conversationAgents conversation
          hub=AR.agentHub agents
          primary=AR.primaryAgent agents
          initial=(initialDesktop (80,25)) {defaultDirectory=Just root}
          apply d effects=snd <$> textPresentationEffects presentation (conversationEffects conversation (\x _->pure (False,x))) d effects
          ui action values d=apply d [AgentAction action values]
          copyTranscript d=do
            target<-captureConversationOperation conversation d >>= right
            requested<-apply d [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt target))]
            let serial=fst (clipboardExport requested)
            tickUntil (pure . (\next->case clipboardExport next of
              (current,Just _)->current==serial
              _->False)) requested
          select ident d=apply d [AgentSidebarAction (ShowAgent ident)]
          configure ident option value d=do
            (receipt,_)<-AH.agentConfiguration hub ident >>= right
            apply d [AgentSidebarAction (ConfigureAgent receipt option value)]
          submit action d=let (prepared,effects)=runCommand (SubmitChat action) d in apply prepared effects
          draft text selected d=setComposerInput (newBuffer text) selected True d
          send text d=submit QuerySubmit (draft text (Selection (T.length text) (T.length text)) d)
          primarySettled marker d=do
            reply<-agentSettingsReply conversation d
            value<-reply >>= right
            pure (field "replying" value==Just False && bufferLength (composerBuffer d)==0 && marker `T.isInfixOf` activeText d)
          tickUntil :: HasCallStack => (Desktop -> IO Bool) -> Desktop -> IO Desktop
          tickUntil=testUntil "provider/body"
          testUntil :: HasCallStack => String -> (Desktop -> IO Bool) -> Desktop -> IO Desktop
          testUntil label test d=do
            answer<-timeout 5000000 (loop d)
            maybe (error ("Agent conversation integration timed out: "++label++"\n"++prettyCallStack callStack)) pure answer
            where loop current=do next<-tickBody presentation conversation current; ok<-test next; if ok then pure next else threadDelay 10000 >> loop next
      shown<-ui "show" [] initial
      connected<-send "Hello" shown >>= tickUntil (primarySettled "Hello")
      tokens<-readIORef granted
      let publicSafe desktop=do
            let readable=T.concat ([body | ident<-M.keys (buffers desktop),Just body<-[sanitizedBuffer desktop ident]]++readableBodies desktop)
                private="private-main-key":tokens
            screen<-capture font desktop False
            ensure "primary transcript never exposes private keys through buffer reads" (all (not . (`T.isInfixOf` readable)) private)
            ensure "primary transcript never exposes private keys through screen capture" (all (not . (`T.isInfixOf` T.pack (show screen))) private)
            history<-AH.historyAgent hub AH.Human primary 0 100 >>= right
            ensure "primary public history never exposes private keys, including split chunks"
              (all (not . (`T.isInfixOf` T.pack (show history))) private)
      publicSafe connected
      primaryHistory<-AH.historyAgent hub AH.Human primary 0 100 >>= right
      let primaryEvents=AH.historyEvents primaryHistory
      ensure "ordinary primary provider output reaches the shared history API"
        (any (\event->AH.historyKind event=="output" && maybe False (T.isInfixOf "Hello") (field "text" (AH.historyDetail event))) primaryEvents)
      ensure "publishing primary output does not manufacture a second human prompt"
        (all ((/="message_queued").AH.historyKind) primaryEvents)
      _<-tickBody presentation conversation connected
      afterIdle<-AH.historyAgent hub AH.Human primary 0 100 >>= right
      ensure "idle synchronization does not replay primary history" (afterIdle==primaryHistory)
      primaryStatus<-AH.statusAgent hub AH.Human primary >>= right
      ensure "primary provider context usage reaches the shared status API"
        ((field "contextUsage" primaryStatus >>= field "used")==Just (120::Int) &&
         (field "contextUsage" primaryStatus >>= field "size")==Just (1000::Int))
      split<-send "split-private" connected >>= tickUntil (\desktop->publicSafe desktop >> primarySettled "split-private" desktop)
      publicSafe split
      nested<-send "nested-private" split >>= tickUntil (\desktop->publicSafe desktop >> primarySettled "nested-private" desktop)
      nestedHistory<-AH.historyAgent hub AH.Human primary 0 100 >>= right
      let nestedEvents=AH.historyEvents nestedHistory
      ensure "primary tools and plans use public provider events"
        (all (\kind->any ((==kind).AH.historyKind) nestedEvents) (["tool","plan"]::[T.Text]) &&
         any (\event->AH.historyKind event=="plan" && "Review" `T.isInfixOf` T.pack (show event)) nestedEvents)
      expanded<-copyTranscript nested
      ensure "raw tool and plan details never retain bearer values" (all (not . (`T.isInfixOf` clipboard expanded)) ("private-main-key":tokens))
      peerCancels<-newIORef (0::Int)
      peerConfigurations<-newIORef (0::Int)
      let peerCapabilities=AH.Capabilities False False False []
          peerDriver=AH.AgentDriver root "private-peer-key" peerCapabilities
            (\_ ->modifyIORef' peerConfigurations (+1) >> pure (Right peerCapabilities))
            (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult)))
            (modifyIORef' peerCancels (+1)) (pure ()) (\_ _ _ _->pure (Left "unsupported"))
      peer<-AH.registerAgent hub "Peer" root peerDriver >>= right
      peerEvents<-AH.updateExternalAgent hub peer peerDriver >>= right
      -- Completion belongs to the exact Hub delivery, independently of the
      -- last displayed record or whether its prepared body has been adopted.
      let primaryResult request expected desktop=do
            receipt<-AH.sendAgent hub (AH.Agent peer) primary request >>= right
            settled<-testUntil (T.unpack request++" delivery") (\_->do
              answer<-AH.waitAgent hub AH.Human primary receipt 0 >>= right
              pure (field "status" answer==Just ("completed"::T.Text))) desktop
            answer<-AH.waitAgent hub AH.Human primary receipt 0 >>= right
            ensure (T.unpack request++" returns its own exact assistant output")
              ((field "result" answer >>= field "text")==Just (expected::T.Text))
            pure settled
      afterTools<-primaryResult "result-after-tools" "First chunk, second chunk." expanded
      withoutOutput<-primaryResult "result-no-output" "" afterTools
      ticket<-AH.sendAgent hub (AH.Agent peer) primary "Count files" >>= right
      -- The submitted prompt already contains "Count files". Provider completion
      -- and adoption of its reply are separate receipts; recovery must compare
      -- against the adopted reply, not an earlier viewport containing the prompt.
      finished<-tickUntil (\d->do
        result<-AH.waitAgent hub AH.Human primary ticket 0 >>= right
        if field "status" result/=Just ("completed"::T.Text) then pure False else do
          text<-canonicalWindowText d
          pure (maybe False (`T.isSuffixOf` text) (field "result" result >>= field "text"))) withoutOutput
      result<-AH.waitAgent hub AH.Human primary ticket 0 >>= right
      ensure "peer message reaches the primary provider and returns text" (maybe False (T.isInfixOf "Count files") (field "result" result >>= field "text"))
      ensure "peer output cannot publish private provider references" (not ("private-main-key" `T.isInfixOf` T.pack (show result)))
      ensure "peer result cannot publish bearer tokens" (not (null tokens) && all (not . (`T.isInfixOf` T.pack (show result))) tokens)
      copied<-copyTranscript finished
      ensure "peer transcript attributes the sender" (("Agent "<>AH.agentIdText peer) `T.isInfixOf` clipboard copied && "not the human user seat" `T.isInfixOf` clipboard copied)
      child<-AH.spawnAgent hub AH.Human (AH.SpawnSpec "Worker" "Permission" root AH.Shared AH.Fresh Nothing Nothing) >>= right
      _<-AH.sendAgent hub AH.Human child "permission" >>= right
      approval<-tickUntil (pure . maybe False (T.isPrefixOf "Agent permission:" . dialogTitle) . dialog) copied
      ensure "agents cannot approve their own UI" (not (guestKeyboardAllowed approval) && not (guestCommandAllowed AgentDirectory))
      _<-AH.cancelAgent hub AH.Human child >>= right
      cleared<-tickUntil (pure . maybe True (not . T.isPrefixOf "Agent permission:" . dialogTitle) . dialog) approval
      ensure "cancel removes stale human approval" (dialog cleared==Nothing)
      peerTicket<-AH.sendAgent hub (AH.Agent primary) peer "Peer attribution fixture" >>= right
      _<-AH.waitAgent hub AH.Human peer peerTicket 1000 >>= right
      let primaryDrafted=draft "primary unsent" (Selection 3 7) cleared
          primaryText=bodyText "" primaryDrafted
      primaryCanonical<-canonicalWindowText primaryDrafted
      earlierSource<-maybe (fail "Primary source capture missing before output") pure
        (M.lookup "" (conversationViews connected) >>= conversationSource)
      sourceKey<-checkpointKey primaryDrafted
      earlierKey<-checkpointKey primaryDrafted {conversationViews=M.adjust
        (\view->view {conversationSource=Just earlierSource}) "" (conversationViews primaryDrafted)}
      unpaintedKey<-checkpointKey primaryDrafted {conversationViews=M.adjust
        (\view->view {conversationLogical=error "Checkpoint key forced adopted logical source"}) "" (conversationViews primaryDrafted)}
      ensure "received source identity invalidates checkpoints without inspecting painted catalogues"
        (sourceKey/=earlierKey && sourceKey==unpaintedKey)
      directoryView<-ui "directory" [] primaryDrafted
      directory<-AH.listAgents hub AH.Human >>= right
      ensure "registered peer remains listed in the directory" (any ((==Just (AH.agentIdText peer)) . field "id") (maybe [] id (field "agents" directory :: Maybe [Value])))
      historyBeforeUsage<-select peer directoryView {dialog=Nothing} >>= tickUntil (pure . T.isInfixOf ("Agent "<>AH.agentIdText primary<>" (peer message)") . activeText)
      let sourceFor ident desktop=M.lookup (AH.agentIdText ident) (conversationViews desktop) >>= conversationSource
          beforeUsage=sourceFor peer historyBeforeUsage
          peerUsage=(71,1000)
      peerEvents (uncurry AH.ProviderUsage peerUsage)
      history<-tickBody presentation conversation historyBeforeUsage
      ensure "usage-only changes update the footer without acquiring another history source"
        (conversationContextUsage historyBeforeUsage==Nothing && conversationContextUsage history==Just peerUsage && beforeUsage/=Nothing &&
         sourceFor peer history==beforeUsage && activeText history==activeText historyBeforeUsage)
      ensure "child opens in the existing protected conversation composer" (activeConversation history && not (guestKeyboardAllowed history))
      let historyText=activeText history
      ensure "history preserves peer identity instead of assigning the human seat" (("Agent "<>AH.agentIdText primary<>" (peer message)") `T.isInfixOf` historyText)
      childTransitions<-mapM (\changed->guestTransitionAllowed history changed []) [history {childAgentSteering=True},history {childAgentContextUsage=Just (1,2)},history {childAgentSettings=agentSettings connected}]
      ensure "agent input cannot manufacture selected-child authority or usage" (not (or childTransitions))
      let childDrafted=draft "child unsent" (Selection 2 5) history
      primaryAgain<-ui "show" [] childDrafted
      ensure "switching restores primary draft caret and transcript" (T.null (conversationTarget primaryAgain) && contents (composerBuffer primaryAgain)=="primary unsent" && composerSelection primaryAgain==Selection 3 7 && activeText primaryAgain==primaryText)
      childAgain<-select peer primaryAgain
      ensure "switching restores child draft caret" (contents (composerBuffer childAgain)=="child unsent" && composerSelection childAgain==Selection 2 5)
      let childTool ident state details=object
            ["toolCallId" .= (ident::T.Text),"title" .= ident,"status" .= (state::T.Text),"rawInput" .= (details::T.Text)]
          actions name desktop=[values | Just w<-[activeWindow desktop],Just controls<-[windowConversationControls desktop w],
            (_,_,action,values)<-hostBodyActions controls,action==name]
          childGroupText=activeText
      AH.recordAgentEvent hub peer "tool" (childTool "child-first" "pending" "first arguments")
      AH.recordAgentEvent hub peer "tool" (childTool "child-second" "pending" "second arguments")
      groupedChild<-tickUntil (pure . (\d->length (actions "toggle-tool-run" d)==1 && "2 tool calls" `T.isInfixOf` activeText d)) childAgain
      ensure "child tools form one collapsed run" (length (actions "toggle-tool-run" groupedChild)==1 &&
        null (actions "toggle-activity" groupedChild) && "2 tool calls" `T.isInfixOf` childGroupText groupedChild)
      let groupValues=case actions "toggle-tool-run" groupedChild of values:_->values; _->error "Missing child run action"
      openChildRun<-ui "toggle-tool-run" groupValues groupedChild >>= tickUntil (pure . (\d->length (actions "toggle-activity" d)==2))
      let firstCall=case actions "toggle-activity" openChildRun of values:_->values; _->error "Missing child call action"
      openChildCall<-ui "toggle-activity" firstCall openChildRun >>= tickUntil (pure . T.isInfixOf "first arguments" . activeText)
      ensure "child call exposes its raw arguments" ("first arguments" `T.isInfixOf` childGroupText openChildCall)
      AH.recordAgentEvent hub peer "tool" (object ["toolCallId" .= ("child-first"::T.Text),"status" .= ("completed"::T.Text),"rawOutput" .= ("first result"::T.Text)])
      AH.recordAgentEvent hub peer "tool" (childTool "child-third" "in_progress" "third arguments")
      streamedChild<-tickUntil (pure . (\d->length (actions "toggle-activity" d)==3 && all (`T.isInfixOf` activeText d) ["3 tool calls","2 running","first result"])) openChildCall
      ensure "child updates count calls rather than events and preserve the open run" (actions "toggle-tool-run" streamedChild==[groupValues] &&
        length (actions "toggle-activity" streamedChild)==3 && "3 tool calls" `T.isInfixOf` childGroupText streamedChild &&
        "2 running" `T.isInfixOf` childGroupText streamedChild)
      ensure "child refresh preserves open call input and all streamed raw output" (all (`T.isInfixOf` childGroupText streamedChild) ["first arguments","first result"])
      switchedPrimary<-ui "show" [] streamedChild
      switchedChild<-select peer switchedPrimary >>= tickUntil (pure . (\d->length (actions "toggle-activity" d)==3 && "first result" `T.isInfixOf` activeText d))
      ensure "child run and call expansion survive switching through Primary" (childGroupText switchedChild==childGroupText streamedChild &&
        actions "toggle-tool-run" switchedChild==[groupValues] && length (actions "toggle-activity" switchedChild)==3)
      collapsedChild<-ui "toggle-tool-run" groupValues switchedChild >>= tickUntil (pure . (\d->null (actions "toggle-activity" d) && not ("first arguments" `T.isInfixOf` activeText d)))
      copiedChild<-copyTranscript collapsedChild
      ensure "collapsed child run retains all raw call updates for copying" (all (`T.isInfixOf` clipboard copiedChild)
        ["first arguments","first result","second arguments","third arguments"])
      reopenedChild<-ui "toggle-tool-run" groupValues collapsedChild >>= tickUntil (pure . (\d->length (actions "toggle-activity" d)==3 && "first arguments" `T.isInfixOf` activeText d))
      ensure "child per-call expansion survives collapsing its run" (childGroupText reopenedChild==childGroupText streamedChild)
      AH.recordAgentEvent hub peer "output" (object ["text" .= ("Reply between child tool runs"::T.Text)])
      AH.recordAgentEvent hub peer "tool" (childTool "child-isolated" "completed" "isolated arguments")
      separatedChild<-tickUntil (pure . (\d->length (actions "toggle-activity" d)==4 && "Reply between child tool runs" `T.isInfixOf` activeText d)) reopenedChild
      ensure "child reply ends a tool run and leaves the next isolated call visible" (actions "toggle-tool-run" separatedChild==[groupValues] &&
        length (actions "toggle-activity" separatedChild)==4 && "Reply between child tool runs" `T.isInfixOf` childGroupText separatedChild)
      let largeTool=object ["title" .= ("Large tool"::T.Text),"payload" .= T.replicate 600000 "x"]
      AH.recordAgentEvent hub peer "tool" largeTool
      AH.recordAgentEvent hub peer "tool" largeTool
      AH.recordAgentEvent hub peer "output" (object ["text" .= ("latest reply after paged tools"::T.Text)])
      paged<-tickUntil (pure . T.isInfixOf "latest reply after paged tools" . activeText) childAgain
      ensure "live child reaches newest reply past history byte cap" ("latest reply after paged tools" `T.isInfixOf` activeText paged)
      _<-AH.cancelAgent hub AH.Human primary >>= right
      afterPrimaryCancel<-tickBody presentation conversation childAgain
      ensure "primary mailbox cancellation does not cancel selected child" . (==0) =<< readIORef peerCancels
      ensure "primary cancellation preserves child target and draft" (conversationTarget afterPrimaryCancel==AH.agentIdText peer && contents (composerBuffer afterPrimaryCancel)=="child unsent")
      let primaryMetadata=childAgain {agentReplying=True,agentSteering=True,agentContextUsage=Just (42,84),agentSettings=[AgentSetting "model" "Model" "model" "primary-model" [("primary-model","Primary")]]}
      ensure "child capabilities do not inherit primary steering or model settings" (not (conversationSteering primaryMetadata) && null (conversationSettings primaryMetadata))
      ensure "child view keeps its own usage when primary context usage changes"
        (conversationContextUsage primaryMetadata==Just peerUsage)
      settingsReply<-agentSettingsReply conversation primaryMetadata
      settingsInfo<-settingsReply >>= right
      ensure "settings snapshot identifies primary scope and does not mix child busy state" (field "scope" settingsInfo==Just ("primary"::T.Text) && field "replying" settingsInfo==Just False)
      cancellingPeer<-ui "cancel" [] afterPrimaryCancel
      cancelledPeer<-tickUntil (\desktop->do
        calls<-readIORef peerCancels
        entry<-AH.statusAgent hub AH.Human peer >>= right
        pure (calls==1 && field "status" entry==Just ("idle"::T.Text) && not (agentReplying desktop))) cancellingPeer
      settingPeer<-configure peer "model" "invented" cancelledPeer
      rejectedPeer<-tickUntil (pure . not . agentReplying) settingPeer
      ensure "unadvertised settings never reach the provider" . (==0) =<< readIORef peerConfigurations
      ensure "child setters cannot reconfigure the primary" (conversationTarget rejectedPeer==AH.agentIdText peer && agentSettings rejectedPeer==agentSettings childAgain)
      liveChild<-AH.spawnAgent hub (AH.Agent primary) (AH.SpawnSpec "Live child" "Inspect source" root AH.Shared AH.Fresh Nothing Nothing) >>= right
      parentTicket<-AH.sendAgent hub (AH.Agent primary) liveChild "parent instruction" >>= right
      _<-AH.waitAgent hub AH.Human liveChild parentTicket 3000 >>= right
      refreshedDirectory<-ui "directory" [] rejectedPeer
      listedNow<-AH.listAgents hub AH.Human >>= right
      ensure "live child remains listed in the directory" (any ((==Just (AH.agentIdText liveChild)) . field "id") (maybe [] id (field "agents" listedNow::Maybe [Value])))
      originalLiveView<-select liveChild refreshedDirectory {dialog=Nothing} >>= tickUntil (pure . T.isInfixOf "controlling parent" . activeText)
      childBeforeRename<-AH.statusAgent hub AH.Human liveChild >>= right
      _<-AH.renameAgent hub AH.Human primary "Renamed parent" >>= right
      renamedParent<-tickUntil (pure . T.isInfixOf "parent: Renamed parent" . activeText) originalLiveView
      childAfterRename<-AH.statusAgent hub AH.Human liveChild >>= right
      ensure "parent rename refreshes the child caption without a child history event"
        (sourceFor liveChild renamedParent/=sourceFor liveChild originalLiveView &&
         (field "nextEvent" childBeforeRename :: Maybe Int)==field "nextEvent" childAfterRename)
      _<-AH.renameAgent hub AH.Human liveChild "Renamed child" >>= right
      liveView<-tickUntil (pure . T.isInfixOf "Renamed child" . activeText) renamedParent
      ensure "child name changes refresh the conversation name and source"
        ((conversationName <$> M.lookup (AH.agentIdText liveChild) (conversationViews liveView))==Just "Renamed child" &&
         sourceFor liveChild liveView/=sourceFor liveChild renamedParent)
      ensure "parent-owned child shows controlling-parent attribution" ("controlling parent" `T.isInfixOf` activeText liveView)
      ensure "live child title uses its model and settings require a registered menu"
        ("small" `T.isInfixOf` conversationTitle liveView && not (commandEnabled liveView AgentChoose))
      changedChild<-configure liveChild "model" "large" liveView
      configuredChild<-tickUntil (pure . (\d->not (agentReplying d) && any ((=="large").settingCurrent) (childAgentSettings d))) changedChild
      ensure "child configuration does not replace primary provider settings" (agentSettings configuredChild==agentSettings liveView && "large" `T.isInfixOf` conversationTitle configuredChild)
      waitingChild<-submit QuerySubmit (draft "steer-wait" (Selection 10 10) configuredChild)
      -- Prior-turn usage survives idle. Wait for this held turn's provider update
      -- and host adoption of the submitted draft before starting another action.
      steerReady<-testUntil "held child turn and accepted query" (pure . (\d->
        childAgentContextUsage d==Just (121,1000) && T.null (contents (composerBuffer d)))) waitingChild
      ensure "child reports its own context usage" (conversationContextUsage steerReady==Just (121,1000))
      steeringChild<-submit SteerSubmit (draft "human direction" (Selection 15 15) steerReady)
      ensure "pending child steering keeps the draft until acknowledged" (contents (composerBuffer steeringChild)=="human direction")
      steeredChild<-tickUntil (pure . (\d->not (agentReplying d) && T.null (contents (composerBuffer d)) && "human direction" `T.isInfixOf` activeText d)) steeringChild
      ensure "child steering retains human peer attribution" ("Human (peer message)" `T.isInfixOf` activeText steeredChild && "human direction" `T.isInfixOf` activeText steeredChild)
      humanSent<-submit QuerySubmit (draft "human followup" (Selection 14 14) steeredChild)
      replied<-tickUntil (pure . (\d->"human followup" `T.isInfixOf` activeText d && T.null (contents (composerBuffer d)))) humanSent
      ensure "accepted human message clears only its own composer" (T.null (contents (composerBuffer replied)) && maybe False ((=="primary unsent").contents.editorDraftBuffer) (M.lookup "" (conversationViews replied) >>= \view->M.lookup (conversationDraftRef view) (editorDrafts replied)))
      ensure "child transcript carries no provider keys" (not ("private-main-key" `T.isInfixOf` activeText replied))
      firstQueued<-submit QuerySubmit (draft "permission" (Selection 10 10) replied)
      secondQueued<-submit QuerySubmit (draft "must-not-replay" (Selection 15 15) firstQueued)
      primaryWhileQueued<-ui "show" [] secondQueued
      configuredPrimary<-ui "configure" ["0","python3",TE.decodeUtf8 (BL.toStrict (encode [script])),"{}"] primaryWhileQueued
      childAfterPrimaryConfig<-select liveChild configuredPrimary
      -- Provider approval and editor-intent publication have separate owners.
      -- Wait for both before sampling a followup that is still being transferred.
      awaiting<-testUntil "child approval and published followup" (\desktop->do
        entry<-AH.statusAgent hub AH.Human liveChild >>= right
        pure (maybe False (T.isPrefixOf "Agent permission:" . dialogTitle) (dialog desktop) &&
          maybe False (>= (1::Int)) (field "queued" entry) && agentQueued desktop>=1)) childAfterPrimaryConfig
      ensure "human can queue a followup while child is running" (agentQueued awaiting>=1)
      _<-AH.cancelAgent hub AH.Human primary >>= right
      childStillWaiting<-tickBody presentation conversation awaiting
      ensure "primary cancellation leaves child approval pending" (maybe False (T.isPrefixOf "Agent permission:" . dialogTitle) (dialog childStillWaiting))
      cancelledChild<-ui "cancel" [] childStillWaiting
      afterChildCancel<-testUntil "idle child with Query available" (\desktop->do
        entry<-AH.statusAgent hub AH.Human liveChild >>= right
        pure (field "status" entry==Just ("idle"::T.Text) && field "queued" entry==Just (0::Int) &&
          dialog desktop==Nothing && not (agentReplying desktop) && submitChatAvailable QuerySubmit desktop)) cancelledChild
      privateConfig<-submit QuerySubmit (draft "private-configuration" (Selection 21 21) afterChildCancel)
      redactedConfig<-testUntil "private configuration query accepted" (pure . (\d->
        not (agentReplying d) && T.null (contents (composerBuffer d)) && null (childAgentSettings d))) privateConfig
      private<-("private-main-key":) <$> readIORef granted
      publicDirectory<-AH.listAgents hub AH.Human >>= right
      publicCapture<-capture font redactedConfig True >>= right
      ensure "child capability keys never reach directory/title or screen text/image input"
        (all (not . (`T.isInfixOf` T.pack (show publicDirectory))) private && all (not . (`T.isInfixOf` T.pack (show (agentSettings redactedConfig)))) private && all (not . (`T.isInfixOf` T.pack (show publicCapture))) private)
      let finalDraft=draft "recover child draft" (Selection 4 9) redactedConfig
          recovery=root </> "conversation-views.checkpoint"
      writeCheckpoint recovery finalDraft >>= right
      recovered<-readCheckpoint recovery initial >>= right
      ensure "selected child and active draft survive recovery" (conversationTarget recovered==AH.agentIdText liveChild && contents (composerBuffer recovered)=="recover child draft" && composerSelection recovered==Selection 4 9)
      let awaitPrimary desktop=do
            text<-canonicalWindowText desktop
            pure (not (T.null (activeText desktop)) && text==primaryCanonical)
          awaitRecovered label desktop=testUntil label awaitPrimary desktop
      restoredPrimary<-ui "show" [] recovered >>= awaitRecovered "hidden primary recovery"
      restoredCanonical<-canonicalWindowText restoredPrimary
      ensure "hidden primary transcript and draft survive recovery" (restoredCanonical==primaryCanonical && contents (composerBuffer restoredPrimary)=="primary unsent")
      ensure "hidden unsent drafts still prevent quiet Exit" (conversationHasDraft recovered && not (null (conversationViews recovered)))
      recoveredShown<-ui "show" [] recovered >>= awaitRecovered "repeated primary recovery"
      shownCanonical<-canonicalWindowText recoveredShown
      ensure "show after switching does not lose primary transcript" (shownCanonical==primaryCanonical)
      caller<-captureQuestionCaller conversation primary >>= right
      (questionView,_)<-questionReply conversation (Just caller) recoveredShown (object ["question" .= ("Choose privately"::T.Text)])
      let privateAnswer=questionView {chatQuestion=fmap (\q->q {questionBuffer=newBuffer "unsent secret answer",questionSelection=Selection 20 20}) (chatQuestion questionView)}
      paintedAnswer<-testUntil "live recovered question prompt and input" (pure . (\d->
        "Choose privately" `T.isInfixOf` activeText d &&
        maybe False (maybe False (const True) . windowQuestion d) (activeWindow d))) privateAnswer
      hiddenQuestion<-select liveChild paintedAnswer
      ensure "hidden primary question answer never becomes readable transcript" (all (not . T.isInfixOf "unsent secret answer") (readableBodies hiddenQuestion))
      writeCheckpoint recovery hiddenQuestion >>= right
      questionBytes<-BL.readFile recovery
      questionCheckpoint<-readCheckpoint recovery initial >>= right
      ensure "hidden transient answer is omitted from recovery"
        (not ("unsent secret answer" `T.isInfixOf` TE.decodeUtf8 (BL.toStrict questionBytes)) &&
         all (not . T.isInfixOf "unsent secret answer" . (\target->bodyText target questionCheckpoint)) (M.keys (conversationViews questionCheckpoint)))
      returnedQuestion<-ui "show" [] hiddenQuestion
      ensure "switching preserves the live primary answer without sending it" (maybe False ((=="unsent secret answer").contents.questionBuffer) (chatQuestion returnedQuestion))
      -- The human-owned child survives an explicit end of the primary's
      -- subtree. Its original approval must still belong to that child.
      writeIORef childPermissionReply Nothing
      _<-AH.sendAgent hub AH.Human child "permission" >>= right
      deciding<-testUntil "independent child approval before primary disconnect"
        (pure . maybe False (T.isPrefixOf "Agent permission:" . dialogTitle) . dialog) returnedQuestion
      approvalDialog<-maybe (fail "Missing child approval dialog") pure (dialog deciding)
      reply<-readIORef childPermissionReply >>= maybe (fail "Missing child approval reply") pure
      readIORef disconnectPrimary >>= id
      disconnected<-tickBody presentation conversation deciding
      pendingAfterDisconnect<-Provider.pollProviderReply reply
      ensure "primary disconnect keeps the exact child approval and unresolved reply"
        (status disconnected=="Agent disconnected." && dialog disconnected==Just approvalDialog && pendingAfterDisconnect==Nothing)
      _<-AH.endAgent hub AH.Human primary >>= right
      ended<-tickBody presentation conversation disconnected
      pendingAfterEnd<-Provider.pollProviderReply reply
      ensure "ending the primary leaves the exact child approval pending"
        (status ended=="Agent session ended." && dialog ended==Just approvalDialog && pendingAfterEnd==Nothing)
      let (approved,effects)=submitDialog 0 approvalDialog ended
      _<-apply approved effects
      chosen<-Provider.pollProviderReply reply
      ensure "the preserved child dialog can submit its original option" (chosen==Just (Right (Just "yes")))
      invalid<-AH.statusAgent hub (AH.Agent primary) primary
      ensure "ended primary loses orchestration authority" (case invalid of Left _->True; _->False)
    C.withConsoles $ \consoles->withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) Nothing (Just ConversationInput.childInput) consoles root $ \conversation->withTextPresentation $ \presentation->do
      recovered<-readCheckpoint (root </> "conversation-views.checkpoint") (initialDesktop (80,25)) >>= right
      (_,shown)<-conversationEffects conversation (\d _->pure (False,d)) recovered [AgentAction "show" []]
      expected<-canonicalWindowText shown
      let awaitBody current=do
            next<-tickBody presentation conversation current
            text<-canonicalWindowText next
            if not (T.null (activeText next)) && text==expected then pure next
              else threadDelay 10000 >> awaitBody next
      readonly<-timeout 5000000 (awaitBody shown) >>= maybe (fail "Read-only primary body preparation timed out") pure
      ensure "missing primary input preserves its recovered transcript without a callable attachment"
        (not (T.null expected) && activeEditorMount readonly==Nothing)
      version<-captureVersion (composerBuffer readonly)
      forM_ [QuerySubmit,SteerSubmit] $ \slot->do
        let (requested,effects)=runCommand (SubmitChat slot) readonly
        (_,denied)<-conversationEffects conversation (\d _->pure (False,d)) requested effects
        sameDraft<-versionCurrent version (composerBuffer denied)
        ensure "unavailable primary input cannot consume the recovered draft or create a submission"
          (null effects && sameDraft && composerSelection denied==composerSelection readonly)
    C.withConsoles $ \consoles->withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) Nothing (Just ConversationInput.primaryInput) Nothing consoles root $ \conversation->do
      recovered<-readCheckpoint (root </> "conversation-views.checkpoint") (initialDesktop (80,25)) >>= right
      let apply desktop effects=snd <$> conversationEffects conversation (\d _->pure (False,d)) desktop effects
      shown<-apply recovered [AgentAction "show" []]
      saved<-maybe (fail "Missing recovered primary view") pure (M.lookup "" (conversationViews shown))
      ensure "missing-presenter fixture retains a recovered primary catalogue" (case conversationLogical saved of Just _->True; _->False)
      version<-captureVersion (composerBuffer shown)
      let preserved label desktop=do
            sameDraft<-versionCurrent version (composerBuffer desktop)
            ensure (label++" preserves the exact recovered draft and selection")
              (sameDraft && composerSelection desktop==composerSelection shown)
            ensure (label++" preserves recovered primary source identities")
              (maybe False (\view->conversationLogical view==conversationLogical saved && conversationSource view==conversationSource saved)
                (M.lookup "" (conversationViews desktop)))
          rejected label desktop=do
            ensure (label++" reports the unavailable plugin") ("plugin" `T.isInfixOf` T.toLower (status desktop))
            preserved label desktop
      denied<-apply shown [AgentAction "send" ["","must not send","false","false","false"]]
      rejected "send without a presenter" denied
      ensure "missing session menu contribution leaves New and Resume inert"
        (null (snd (runCommand AgentNew shown)) && null (snd (runCommand AgentResume shown)))
      let (submitted,effects)=runCommand (SubmitChat QuerySubmit) shown
      ensure "recovered primary draft has a real submit action" (not (null effects))
      deniedSubmit<-apply submitted effects
      rejected "editor submit without a presenter" deniedSubmit
      settingsReply<-agentSettingsReply conversation deniedSubmit
      settings<-settingsReply >>= right
      ensure "rejected primary input never starts its provider" (field "connected" settings==Just False)
      let primary=AR.primaryAgent (conversationAgents conversation)
      caller<-captureQuestionCaller conversation primary >>= right
      (questionView,reply)<-questionReply conversation (Just caller) shown (object ["question" .= ("Must not allocate a question"::T.Text)])
      questionResult<-reply
      ensure "missing presenter rejects a new question before creating its input"
        (case (questionResult,chatQuestion questionView) of (Left _,Nothing)->True; _->False)
      preserved "rejected question without a presenter" questionView
    recoveryRecord<-newSessionRecord Nothing ["--",root]
    rememberSession recoveryRecord
    let recoveredPath=root </> "newer-child.checkpoint"
        fakeDriver=AH.AgentDriver root "private-recovery-child" (AH.Capabilities False False False [])
          (\_ ->pure (Right (AH.Capabilities False False False []))) (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult))) (pure ()) (pure ()) (\_ _ _ _->pure (Left "unsupported"))
    C.withConsoles $ \consoles->
      withConversationAt Nothing (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput)
        (Just ConversationInput.childInput) consoles root $ \conversation->withTextPresentation $ \presentation->do
          let hub=AR.agentHub (conversationAgents conversation)
              initial=initialDesktop (80,25)
              adopt d effects=snd <$> conversationEffects conversation (\desktop _->pure (False,desktop)) d effects
              showChild ident d=adopt d [AgentSidebarAction (ShowAgent ident)]
              await marker d=timeout 5000000 (loop d) >>= maybe (fail ("Missing child history: "++T.unpack marker)) pure
                where loop current=do
                        next<-tickBody presentation conversation current
                        if marker `T.isInfixOf` activeText next then pure next else threadDelay 10000 >> loop next
              output text=object ["text" .= (text::T.Text)]
          ended<-AH.registerAgent hub "Ended child" root fakeDriver >>= right
          AH.recordAgentEvent hub ended "output" (output "history from an ended child")
          _<-AH.endAgent hub AH.Human ended >>= right
          endedView<-showChild ended initial >>= await "history from an ended child"
          ensure "an ended child opens readable history with its name and no Query"
            (conversationTitle endedView=="Ended child" && not (submitChatAvailable QuerySubmit endedView) &&
              null (childAgentSettings endedView))
          let draft=setComposerInput (newBuffer "draft kept for later") (Selection 1 5) True endedView
              (requested,effects)=runCommand (SubmitChat QuerySubmit) draft
          ensure "read-only child history leaves the draft editable"
            (null effects && contents (composerBuffer requested)=="draft kept for later" &&
              composerSelection requested==Selection 1 5)

          active<-AH.registerAgent hub "Live then ended" root fakeDriver >>= right
          AH.recordAgentEvent hub active "output" (output "first visible child message")
          live<-showChild active initial >>= await "first visible child message"
          AH.recordAgentEvent hub active "output" (output "final message before end")
          _<-AH.endAgent hub AH.Human active >>= right
          final<-await "final message before end" live
          ensure "an ended visible child adopts its final events without replacing its name"
            (conversationTitle final=="Live then ended" && not (submitChatAvailable QuerySubmit final))

          failedChild<-AH.registerAgent hub "Disconnected child" root fakeDriver >>= right
          emit<-AH.updateExternalAgent hub failedChild fakeDriver >>= right
          emit (AH.ProviderUpdate "output" (output "last message before disconnect"))
          emit AH.ProviderClosed
          failedView<-showChild failedChild initial >>= await "last message before disconnect"
          ensure "a disconnected child opens its final history without allowing Query"
            (conversationTitle failedView=="Disconnected child" && not (submitChatAvailable QuerySubmit failedView))

    recoveredChild<-environment "THC_EDIT_SESSION" (Just (sessionId recoveryRecord)) $ C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \conversation -> withTextPresentation $ \presentation->do
      let agents=conversationAgents conversation
          hub=AR.agentHub agents
      child<-AH.registerAgent hub "Recovered child" root fakeDriver >>= right
      AH.recordAgentEvent hub child "output" (object ["text" .= ("older Hub history"::T.Text)])
      (_,selected)<-conversationEffects conversation (\d _->pure (False,d)) (initialDesktop (80,25)) [AgentSidebarAction (ShowAgent child)]
      let awaitOlder current=do
            next<-tickBody presentation conversation current
            if "older Hub history" `T.isInfixOf` activeText next then pure next else threadDelay 10000 >> awaitOlder next
      older<-timeout 5000000 (awaitOlder selected) >>= maybe (fail "Original child body preparation timed out") pure
      let newer=(setComposerInput (newBuffer "recovered draft") (Selection 0 0) True older) {agentReplying=True,agentQueued=5}
      writeCheckpoint recoveredPath newer >>= right
      -- The independent durable source enters through the real schema5 trust
      -- boundary. A painted refresh cannot create logical transcript authority.
      encoded<-BL.readFile recoveredPath
      value<-either error pure (eitherDecode encoded)
      let text="newer Desktop child transcript"::T.Text
          item=object ["id" .= (0::Int),"revision" .= (0::Int),"content" .=
            object ["kind" .= ("reply"::T.Text),"role" .= ("Agent"::T.Text),"markdown" .= text]]
          replaceView (Object fields)
            | KM.lookup "target" fields==Just (toJSON (AH.agentIdText child))=
                Object (KM.insert "body" (object ["items" .= [item]])
                  (KM.insert "anchor" Null
                    (KM.insert "replySelection" (toJSON (toJSON (0::Int,0::Int,0::Int),toJSON (0::Int,0::Int,T.length text))) fields)))
          replaceView other=other
          input=case value of
            Object fields | Just (Array entries)<-KM.lookup "conversationViews" fields->
              Object (KM.insert "conversationViews" (Array (fmap replaceView entries)) fields)
            _->error "Missing fixture conversation views"
      BL.writeFile recoveredPath (encode input)
      acquired<-readCheckpoint recoveredPath (initialDesktop (80,25)) >>= right
      writeCheckpoint recoveredPath (fst (runCommand Close acquired)) >>= right
      AR.activateAgentCheckpoint agents
      AR.checkpointAgents agents >>= right
      pure child
    environment "THC_EDIT_SESSION" (Just (sessionId recoveryRecord)) $ C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root $ \conversation -> withTextPresentation $ \presentation->do
      recovered<-readCheckpoint recoveredPath (initialDesktop (80,25)) >>= right
      (_,shown)<-conversationEffects conversation (\d _->pure (False,d)) recovered
        [AgentSidebarAction (ShowAgent recoveredChild)]
      let awaitBody current=do
            next<-tickBody presentation conversation current
            if "newer Desktop child transcript" `T.isInfixOf` activeText next then pure next
              else threadDelay 10000 >> awaitBody next
      readonly<-timeout 5000000 (awaitBody shown) >>= maybe (fail "Read-only child body preparation timed out") pure
      ensure "a missing child-input plugin still presents the recovered transcript"
        (activeEditorMount readonly==Nothing && contents (composerBuffer readonly)=="recovered draft")
      version<-captureVersion (composerBuffer readonly)
      forM_ [QuerySubmit,SteerSubmit] $ \slot->do
        let (requested,effects)=runCommand (SubmitChat slot) readonly
        (_,denied)<-conversationEffects conversation (\d _->pure (False,d)) requested effects
        sameDraft<-versionCurrent version (composerBuffer denied)
        ensure "unavailable child input cannot consume the recovered draft or create a submission"
          (null effects && sameDraft && composerSelection denied==composerSelection readonly && agentQueued denied==0)
      (_,hubOnly)<-conversationEffects conversation (\d _->pure (False,d)) (initialDesktop (80,25))
        [AgentSidebarAction (ShowAgent recoveredChild)]
      let awaitHubHistory current=do
            next<-tickBody presentation conversation current
            if "older Hub history" `T.isInfixOf` activeText next then pure next
              else threadDelay 10000 >> awaitHubHistory next
      restoredHub<-timeout 5000000 (awaitHubHistory hubOnly) >>= maybe (fail "Recovered Hub-only history timed out") pure
      ensure "a recovered child without a Desktop body reads its saved Hub history"
        (conversationTitle restoredHub=="Recovered child" && not (submitChatAvailable QuerySubmit restoredHub))
    environment "THC_EDIT_SESSION" (Just (sessionId recoveryRecord)) $ C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \conversation -> withTextPresentation $ \presentation->do
      recovered<-readCheckpoint recoveredPath (initialDesktop (80,25)) >>= right
      closedRetained<-tickBody presentation conversation recovered
      ensure "a hidden recovered child catalogue stays closed before explicit show"
        (null (windows closedRetained) && M.null (pluginWindows closedRetained) &&
         conversationTarget closedRetained==AH.agentIdText recoveredChild)
      (_,shown)<-conversationEffects conversation (\d _->pure (False,d)) closedRetained
        [AgentSidebarAction (ShowAgent recoveredChild)]
      let awaitRecovered current=do
            next<-tickBody presentation conversation current
            if "newer Desktop child transcript" `T.isInfixOf` activeText next then pure next
              else threadDelay 10000 >> awaitRecovered next
      retained<-timeout 5000000 (awaitRecovered shown) >>= maybe (fail "Hidden recovered child body preparation timed out") pure
      ensure "stale recovered Hub history cannot overwrite newer logical transcript"
        ("newer Desktop child transcript" `T.isInfixOf` activeText retained && not ("older Hub history" `T.isInfixOf` activeText retained) && contents (composerBuffer retained)=="recovered draft")
      ensure "recovered child projects current status while retaining text" (not (agentReplying retained) && agentQueued retained==0)
      let (copyRequested,copyEffects)=runCommand Copy retained
      ensure "recovered selection uses the actual logical copy worker" (case copyEffects of [CopyConversation{}]->True; _->False)
      (_,copying)<-textPresentationEffects presentation
        (conversationEffects conversation (\d _->pure (False,d))) copyRequested copyEffects
      let awaitCopy current=do
            next<-tickBody presentation conversation current
            if clipboard next=="newer Desktop child transcript" then pure next else threadDelay 10000 >> awaitCopy next
      copied<-timeout 5000000 (awaitCopy copying) >>= maybe (fail "Recovered logical copy timed out") pure
      ensure "recovered transcript remains copyable before reconnect" (clipboard copied=="newer Desktop child transcript")
      rawTarget<-captureConversationOperation conversation copied >>= right
      (_,rawRequested)<-textPresentationEffects presentation
        (conversationEffects conversation (\d _->pure (False,d))) copied [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt rawTarget))]
      let serial=fst (clipboardExport rawRequested)
          awaitRaw current=do
            next<-tickBody presentation conversation current
            case clipboardExport next of
              (actual,Just _) | actual==serial->pure next
              _->threadDelay 10000 >> awaitRaw next
      rawCopied<-timeout 5000000 (awaitRaw rawRequested) >>= maybe (fail "Recovered full copy timed out") pure
      ensure "raw recovered copy retains sender and source before reconnect"
        (clipboard rawCopied=="Agent\nnewer Desktop child transcript")
      lateTarget<-captureConversationOperation conversation rawCopied >>= right
      let (newerCopy,newerEffects)=runCommand Copy rawCopied
      (_,newerRequested)<-textPresentationEffects presentation
        (conversationEffects conversation (\d _->pure (False,d))) newerCopy newerEffects
      let newerSerial=fst (clipboardExport newerRequested)
      (_,lateRefused)<-textPresentationEffects presentation
        (conversationEffects conversation (\d _->pure (False,d))) newerRequested [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt lateTarget))]
      ensure "older raw-copy receipt cannot advance over a newer Copy intent"
        (fst (clipboardExport lateRefused)==newerSerial)
      staleTarget<-captureConversationOperation conversation lateRefused >>= right
      (_,staleCopy)<-textPresentationEffects presentation
        (conversationEffects conversation (\d _->pure (False,d))) lateRefused [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt staleTarget))]
      let staleSerial=fst (clipboardExport staleCopy)
          hub=AR.agentHub (conversationAgents conversation)
      _<-AH.updateExternalAgent hub recoveredChild fakeDriver >>= right
      AH.recordAgentEvent hub recoveredChild "output" (object ["text" .= ("new live child output"::T.Text)])
      let awaitLive current=do
            next<-tickBody presentation conversation current
            if "new live child output" `T.isInfixOf` activeText next then pure next else threadDelay 10000 >> awaitLive next
      capturedLive<-tickConversation conversation staleCopy
      refreshed<-timeout 5000000 (awaitLive capturedLive) >>= maybe (fail "Live recovered body preparation timed out") pure
      ensure "reconnect retires a pending copy from the recovered provider"
        (clipboardExport refreshed==(staleSerial,Nothing))
      ensure "live output replaces frozen recovered presentation" ("new live child output" `T.isInfixOf` activeText refreshed)
      ensure "live recovery refresh retains the existing frame geometry"
        (map (\w->(windowId w,bounds w)) (windows refreshed)==map (\w->(windowId w,bounds w)) (windows retained))
      let closed=fst (runCommand Close refreshed)
      AH.recordAgentEvent hub recoveredChild "output" (object ["text" .= ("output after close"::T.Text)])
      stayedClosed<-tickBody presentation conversation closed
      ensure "live child output cannot reopen or focus its closed conversation"
        (map windowId (windows stayedClosed)==map windowId (windows closed) &&
          fmap windowId (activeWindow stayedClosed)==fmap windowId (activeWindow closed))
    corrupt<-newSessionRecord Nothing ["--",root]
    rememberSession corrupt
    checkpoint<-(++".agents.json") <$> checkpointPath (sessionId corrupt)
    writeFile checkpoint "{incomplete"
    environment "THC_EDIT_SESSION" (Just (sessionId corrupt)) $ C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \conversation -> withTextPresentation $ \presentation->do
      noticed<-tickBody presentation conversation (initialDesktop (80,25))
      ensure "agent checkpoint failures reach the status line" ("checkpoint" `T.isInfixOf` status noticed && "retained" `T.isInfixOf` status noticed)
      consumed<-tickBody presentation conversation noticed {status="ordinary status"}
      ensure "agent runtime notices are shown only once" (status consumed=="ordinary status")
  where
    right=either (error . T.unpack) pure
    ensure label ok=unless ok (error label)

-- Run the same existing protocol and presentation owners as the application's
-- final body phase; tests wait for adopted text rather than provider status.
tickBody :: TextPresentation -> ConversationState -> Desktop -> IO Desktop
tickBody owner conversation current=do
  protocol<-tickConversation conversation current
  requests<-conversationBodyRequests conversation protocol
  (prepared,completed)<-tickTextPresentation owner requests protocol
  adoptConversationBodies conversation completed prepared

-- Public read_window acquisition checks exact logical source independently of
-- width, bubble furniture and the asynchronously adopted bounded viewport.
canonicalWindowText :: Desktop -> IO T.Text
canonicalWindowText desktop=do
  window<-maybe (fail "No canonical conversation frame") pure (activeWindow desktop)
  target<-either (fail . T.unpack) pure (windowReadTarget desktop (windowId window))
  arguments<-either (fail . T.unpack) pure (WR.readArguments (Just (windowId window)) 1 1000)
  image<-captureWindow desktop target >>= either (fail . T.unpack) pure
  page<-windowPage image arguments >>= either (fail . T.unpack) pure
  let value=codecEncode BufferTools.windowOutput page
  case (field "text" value,field "truncated" value,field "lineCount" value::Maybe Int,field "totalLines" value) of
    (Just text,Just False,Just count,Just total) | count==total->pure text
    _->fail "Canonical recovery fixture requires one complete read page"

bodyText :: T.Text -> Desktop -> T.Text
bodyText target desktop=maybe "" (\prepared->let text=W.preparedWindowText prepared in contentSlice text 0 (contentLength text))
  (conversationBodySnapshot target desktop)

readableBodies :: Desktop -> [T.Text]
readableBodies desktop=[contentSlice text 0 (contentLength text) | target<-M.keys (conversationViews desktop),
  Just prepared<-[conversationBodySnapshot target desktop],Just (_,text)<-[sanitizedPreparedContent prepared]]

field :: FromJSON a => Key -> Value -> Maybe a
field key=parseMaybe (withObject "field" (.:key))
environment :: String -> Maybe String -> IO a -> IO a
environment key value action=bracket (lookupEnv key <* put value) put (const action)
  where put=maybe (unsetEnv key) (setEnv key)
temporary :: IO FilePath
temporary=do root<-getTemporaryDirectory; (path,h)<-openTempFile root "agent-integration"; hClose h; removeFile path; createDirectory path; canonicalizePath path
fixture :: String
fixture=unlines
  ["import sys,json,time"
  ,"tokens=[]; pending=None; chosen={'model':'small','effort':'low'}"
  ,"def options(): return [{'id':'model','name':'Model','category':'model','type':'select','currentValue':chosen['model'],'options':[{'value':'small','name':'Small'},{'value':'large','name':'Large'}]},{'id':'effort','name':'Effort','category':'thought_level','type':'select','currentValue':chosen['effort'],'options':[{'value':'low','name':'Low'},{'value':'high','name':'High'}]}]"
  ,"def send(x): print(json.dumps(x),flush=True)"
  ,"for line in sys.stdin:"
  ," r=json.loads(line); m=r.get('method'); p=r.get('params',{}); v={}"
  ," if m=='initialize': v={'protocolVersion':1,'_meta':{'steering':{'supported':True}},'agentCapabilities':{'loadSession':True}}"
  ," elif m in ('session/new','session/load'):"
  ,"  tokens=[e['value'] for s in p.get('mcpServers',[]) for e in s.get('env',[]) if e['name']=='THC_EDIT_MCP_TOKEN']"
  ,"  v={'sessionId':'private-main-key','configOptions':options()}"
  ," elif m=='session/set_config_option': chosen[p['configId']]=p['value']; v={'configOptions':options()}"
  ," elif m=='_session/steering':"
  ,"  v={'outcome':'injected'}"
  ,"  if pending is not None: send({'jsonrpc':'2.0','id':pending,'result':{'stopReason':'end_turn'}}); pending=None"
  ," elif m=='session/prompt':"
  ,"  text=\"\\n\".join(block['text'] for block in p['prompt'])+' private-main-key '+str(tokens)"
  ,"  send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':'usage_update','used':120,'size':1000}}})"
  ,"  if any(block['text'].strip().endswith('result-after-tools') for block in p['prompt']):"
  ,"   for chunk in ['First chunk, ','second chunk.']: send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':chunk}}}})"
  ,"   for kind,status in [('tool_call','pending'),('tool_call_update','completed')]: send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':kind,'toolCallId':'trailing-result-tool','title':'Trailing tool','status':status}}})"
  ,"   send({'jsonrpc':'2.0','id':r['id'],'result':{'stopReason':'end_turn'}}); continue"
  ,"  if any(block['text'].strip().endswith('result-no-output') for block in p['prompt']):"
  ,"   send({'jsonrpc':'2.0','id':r['id'],'result':{'stopReason':'end_turn'}}); continue"
  ,"  if any(block['text'].strip().endswith('steer-wait') for block in p['prompt']):"
  ,"   pending=r['id']; send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':'usage_update','used':121,'size':1000}}}); continue"
  ,"  if 'private-configuration' in text:"
  ,"   cfg=options(); cfg[0]['currentValue']='private-main-key'; cfg[1]['options'][0]['name']=str(tokens); send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':'config_option_update','configOptions':cfg}}})"
  ,"  if 'split-private' in text:"
  ,"   for kind in ['agent_message_chunk','user_message_chunk']:"
  ,"    for secret in ['private-main-key']+tokens:"
  ,"     for part in [secret[:8],secret[8:17],secret[17:]+' ']:"
  ,"      send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':kind,'content':{'type':'text','text':part}}}}); send({'jsonrpc':'2.0','id':999,'result':{}}); time.sleep(0.03)"
  ,"   send({'jsonrpc':'2.0','id':r['id'],'result':{'stopReason':'end_turn'}}); continue"
  ,"  if 'nested-private' in text:"
  ,"   for kind in ['tool_call','plan']: send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':kind,'toolCallId':'nested','title':str(tokens),'rawInput':{'nested':[{'private-main-key':tokens}]},'entries':[{'content':'Review '+str(tokens)+' private-main-key','priority':'high','status':'in_progress'}]}}})"
  ,"  if any(block['text'].strip().endswith('permission') for block in p['prompt']):"
  ,"   pending=r['id']; send({'jsonrpc':'2.0','id':'permit','method':'session/request_permission','params':{'sessionId':'private-main-key','toolCall':{'title':'Write file'},'options':[{'optionId':'yes','name':'Allow','kind':'allow_once'},{'optionId':'no','name':'Reject','kind':'reject_once'}]}}); continue"
  ,"  send({'jsonrpc':'2.0','method':'session/update','params':{'sessionId':'private-main-key','update':{'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':text}}}})"
  ,"  v={'stopReason':'end_turn'}"
  ," elif m=='session/cancel' and pending is not None:"
  ,"  send({'jsonrpc':'2.0','id':pending,'result':{'stopReason':'cancelled'}}); pending=None"
  ," if m and 'id' in r: send({'jsonrpc':'2.0','id':r['id'],'result':v})"]
