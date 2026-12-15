-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE CPP, OverloadedStrings #-}
-- | Resume sidecar, acquisition queue, and launch catalogue integration checks.
module ConversationLifecycleCheck
  ( resumePersistenceChecks, disconnectedQueueChecks, launchCatalogueChecks, namedLaunchChecks, configurationCancellationChecks, configurationOrderChecks
  ) where

import AgentHubCheck (completedTurn,emptyTurnResult)
import ConversationFixture
import Control.Concurrent (myThreadId,threadDelay,yield)
import Control.Concurrent.Async (wait,withAsync)
import Control.Concurrent.MVar (newEmptyMVar,putMVar,takeMVar,tryPutMVar,tryReadMVar)
import qualified Control.Concurrent.STM as STM
import Control.Exception (bracket,finally)
import Control.Monad (forM_,unless,void,when)
import Data.Aeson (decodeStrict',encode,object,(.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (newIORef,modifyIORef',readIORef,writeIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe,isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Graphics.Vty as V
import GHC.Conc (ThreadStatus(..),threadStatus)
import Hide.Accessibility (SemanticAudience(..),dialogSemantics)
import Hide.AgentAccess (grantAgentAccess,resolveAgentAccess)
import qualified Hide.AgentHub as AH
import qualified Hide.AgentRuntime as AR
import qualified Hide.AgentTranscript as AgentTranscript
import Hide.Buffer
import qualified Hide.Consoles as C
import Hide.Conversation (captureConversationOperation,captureConversationSession,conversationAgents,conversationEffects,withConversationAt)
import qualified Hide.Conversation as Conversation
import qualified Hide.ConversationInput as ConversationInput
import qualified Hide.MenuCommands as MenuHost
import Hide.Model
import qualified Hide.Plugin.Agent as ProviderAgent
import qualified Hide.Plugin.ConversationSession as Session
import qualified Hide.Plugin.Menu as HideMenu
import qualified Hide.Plugin.Provider as Provider
import Hide.Session (checkpointPath,newSessionRecord,sessionId)
import qualified Hide.SidebarCommands as SidebarHost
import System.Directory (createDirectory,createDirectoryIfMissing,removeDirectory,removeFile,removePathForcibly)
import System.Environment (lookupEnv,setEnv,unsetEnv)
import System.FilePath ((</>),takeDirectory)
#ifndef mingw32_HOST_OS
import System.Directory (createFileLink)
import System.Posix.Files (createNamedPipe)
#endif
import System.Timeout (timeout)

configurationCancellationChecks :: IO ()
configurationCancellationChecks=configurationChecks True

configurationOrderChecks :: IO ()
configurationOrderChecks=configurationChecks False

configurationChecks :: Bool -> IO ()
configurationChecks cancelControl=bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $
  scoped "THC_EDIT_SESSION" Nothing $
  C.withConsoles $ \consoles->forM_ [True,False] $ \finishFirst->do
    owner<-newEmptyMVar
    entered<-newEmptyMVar
    release<-newEmptyMVar
    ended<-newEmptyMVar
    let initialModel=if cancelControl then "old" else "requested"
        caps model=AH.Capabilities False False False
          [AH.ConfigChoice "model" "model" model [("old","Old"),("requested","Requested"),("verified","Verified")]]
        acquire _ identity _ _ _ _ request emit=do
          let directory=AH.spawnDirectory (AH.startSpec request)
          putMVar owner (identity,directory,emit)
          pure (Right (AH.AgentDriver directory "configuration" (caps initialModel)
            (\_->(myThreadId >>= putMVar entered >> takeMVar release >> pure (Right (caps "requested"))) `finally` putMVar ended ())
            (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult)))
            (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering"))))
        await label action=timeout 5000000 action >>= maybe (error label) pure
        untilTick runtime predicate d=do
          next<-Conversation.tickConversation runtime d
          if predicate next then pure next else threadDelay 1000 >> untilTick runtime predicate next
        waitForWorker worker=threadStatus worker >>= \workerStatus->case workerStatus of
          ThreadFinished->pure ()
          ThreadDied->error "configuration worker died"
          _->yield >> waitForWorker worker
    withConversationAt (Just acquire) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
      let desktop=(initialDesktop (80,25)) {defaultDirectory=Just root}
      opening<-sessionMenuAction runtime AgentNew Nothing desktop
      opened<-await "configuration fixture provider didn't open" $
        untilTick runtime ((==[initialModel]) . map settingCurrent . agentSettings) opening
      (identity,directory,emit)<-await "configuration provider identity" (takeMVar owner)
      let agents=conversationAgents runtime
          cancelBeforePublication=AR.primaryCancellationAction agents directory (Just identity) "configuration" Nothing
          exercise d=withAsync (AH.configureAgent (AR.agentHub agents) (AR.primaryAgent agents) "model" "requested") $ \configure->do
            configuring<-await "configuration was not admitted" $
              untilTick runtime ((=="Updating conversation settings...") . status) d
            worker<-await "configuration worker did not start" (takeMVar entered)
            let notify=emit (ProviderAgent.ProviderCapabilities (caps "verified"))
                finish=putMVar release () >> await "configuration worker did not finish" (waitForWorker worker)
            if cancelControl then do
              when finishFirst finish
              -- The idle cancellation action can resolve its control reply
              -- independently of the editor's next tick.
              cancelBeforePublication
              result<-await "cancelled configuration reply did not settle" (wait configure)
              check "cancelled configuration did not acknowledge success" (either (const True) (const False) result)
              notify
              retired<-await "editor did not drop the cancelled configuration" $
                untilTick runtime (not . agentReplying) configuring
              unless finishFirst (await "editor did not cancel the configuration worker" (takeMVar ended))
              check "verified settings survive cancelled configuration adoption"
                (map settingCurrent (agentSettings retired)==["verified"] && status retired=="Conversation settings cancelled.")
            else do
              if finishFirst then finish >> notify else notify >> finish
              settled<-await "ordered configuration did not settle" $
                untilTick runtime (not . agentReplying) configuring
              await "configuration success reply" (wait configure) >>= either (error . T.unpack) pure
              let model=if finishFirst then "verified" else "requested"
              check ("latest publication owns the displayed model: "++T.unpack model)
                (map settingCurrent (agentSettings settled)==[model] && status settled=="Conversation settings updated.")
              settings<-AH.agentConfiguration (AR.agentHub agents) (AR.primaryAgent agents) >>= either (error . T.unpack) pure
              check "Hub settings use the same publication order" (map AH.configCurrent (snd settings)==[model])
      exercise opened
  where
    scoped name value action=bracket (lookupEnv name <* put value) put (const action)
      where put=maybe (unsetEnv name) (setEnv name)

retryLaunch :: Session.ConversationOperationTarget receipt -> Maybe Provider.ProviderLaunch
retryLaunch target=(\(_,_,launch)->launch) <$> Session.operationProviderRetry target

retryMode :: Session.ConversationOperationTarget receipt -> Maybe Session.LaunchSaveMode
retryMode target=(\(mode,_,_)->mode) <$> Session.operationProviderRetry target

retryName :: Session.ConversationOperationTarget receipt -> Maybe T.Text
retryName target=(\(_,name,_)->name) <$> Session.operationProviderRetry target

resumePersistenceChecks :: IO ()
resumePersistenceChecks=bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $
  scoped "THC_EDIT_SESSION" Nothing $
  C.withConsoles $ \consoles->do
    firstSave<-newEmptyMVar
    newestSave<-newEmptyMVar
    releaseFirst<-newEmptyMVar
    releaseNewest<-newEmptyMVar
    exiting<-newEmptyMVar
    malformedStopped<-newEmptyMVar
    malformedStops<-newIORef (0::Int)
    attempts<-newIORef []
    let caps=AH.Capabilities False False False []
        malformedId="private-malformed\NULsession"
        driverFor sid stop=AH.AgentDriver root sid caps
          (const (pure (Right caps))) (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult)))
          (pure ()) stop (\_ _ _ _->pure (Left "No steering"))
        acquire _ _ _ _ _ _ request emit=pure $ case AH.startResume request of
          Just "failed"->Left "Fixture startup refused."
          Just "malformed-driver"->Right (driverFor malformedId
            (modifyIORef' malformedStops (+1) >> emit ProviderAgent.ProviderClosed >> void (tryPutMVar malformedStopped ())))
          requested->Right (driverFor (fromMaybe "first" requested) (pure ()))
        persistResume persistRecord path launch cwd ident=do
          modifyIORef' attempts (++[ident])
          case ident of
            "first"->putMVar firstSave () >> takeMVar releaseFirst >> pure (Left "Outdated write failure.")
            "latest"->do
              putMVar newestSave path
              takeMVar releaseNewest
              persistRecord path launch cwd ident
            _->pure (Left "Unexpected queued record.")
        await label io=timeout 5000000 io >>= maybe (error label) pure
        waitFor runtime predicate d=do
          next<-Conversation.tickConversation runtime d
          if predicate next then pure next else threadDelay 1000 >> waitFor runtime predicate next
        activate runtime command sid d=do
          pending<-sessionMenuAction runtime command sid d
          await "conversation adoption should continue while a resume write is blocked" $
            waitFor runtime (\desktop->not (agentReplying desktop) && status desktop=="Conversation ready.") pending
        releaseGates=void (tryPutMVar releaseFirst ()) >> void (tryPutMVar releaseNewest ())
        run=Conversation.withConversationResumeWriter persistResume Nothing (Just acquire)
          (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
            first<-activate runtime AgentNew Nothing (initialDesktop (80,25))
            await "first write reached the gate" (takeMVar firstSave)
            second<-activate runtime AgentResume (Just "queued") first
            latest<-activate runtime AgentResume (Just "latest") second
            captured<-captureConversationSession runtime latest >>= either (error . T.unpack) pure
            check "Resume uses the latest adopted ID while its sidecar is still pending"
              (Session.conversationResumeId captured=="latest")
            failed<-sessionMenuAction runtime AgentResume (Just "failed") latest
            rolledBack<-await "failed resume rolls back while persistence is blocked" $
              waitFor runtime (maybe False ((=="Cannot start agent") . dialogTitle) . dialog) failed
            kept<-captureConversationSession runtime rolledBack >>= either (error . T.unpack) pure
            check "failed startup leaves the latest adopted ID intact" (Session.conversationResumeId kept=="latest")
            malformed<-sessionMenuAction runtime AgentResume (Just "malformed-driver")
              (fst (runCommand DialogCancel rolledBack))
            rejected<-await "malformed provider-issued session ID causes startup failure" $
              waitFor runtime (maybe False ((=="Cannot start agent") . dialogTitle) . dialog) malformed
            await "driver with malformed session ID was stopped" (takeMVar malformedStopped)
            check "intentional driver close preserves the private validation error"
              (status rejected=="The agent provider returned an invalid Session ID." && case dialog rejected of
                Just dg->"invalid Session ID" `T.isInfixOf` T.unwords (body dg) &&
                  not ("private-malformed" `T.isInfixOf` T.unwords (body dg))
                _->False)
            stillKept<-captureConversationSession runtime rejected >>= either (error . T.unpack) pure
            check "rejecting a malformed provider-issued ID preserves the remembered session"
              (Session.conversationResumeId stillKept=="latest" && not ("private-malformed" `T.isInfixOf` status rejected))
            putMVar releaseFirst ()
            path<-await "latest write reached its gate" (takeMVar newestSave)
            noticed<-Conversation.tickConversation runtime rejected
            check "failure of an older write does not replace the current status"
              (not ("Outdated write failure" `T.isInfixOf` status noticed))
            putMVar exiting path
    withAsync run $ \worker->flip finally releaseGates $ do
      -- The final save remains gated until the scoped runtime is on its way out.
      -- Releasing it lets normal shutdown finish and makes the sidecar readable.
      path<-await "latest save is queued for shutdown" (takeMVar exiting)
      putMVar releaseNewest ()
      await "shutdown drained the latest resume record" (wait worker)
      check "the malformed provider driver is stopped exactly once" . (==1) =<< readIORef malformedStops
      check "only the in-flight record and latest adopted record reach persistence" . (==["first","latest"]) =<< readIORef attempts
      saved<-decodeStrict' <$> BS.readFile path
      check "normal shutdown leaves the latest adopted record on disk"
        ((saved >>= field "sessionId")==Just ("latest"::T.Text))
  where
    scoped name value action=bracket (lookupEnv name <* put value) put (const action)
      where put=maybe (unsetEnv name) (setEnv name)

disconnectedQueueChecks :: IO ()
disconnectedQueueChecks=bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $
  scoped "THC_EDIT_SESSION" Nothing $
  C.withConsoles $ \consoles->do
    let config=root </> "config" </> "thc-edit"
        launchValue executable=object ["executable" .= (executable::T.Text),"arguments" .= ([]::[T.Text]),
          "environment" .= object []]
    createDirectoryIfMissing True config
    BL.writeFile (config </> "agents.json") (encode (object ["selected" .= ("Default"::T.Text),
      "launches" .= object ["Default" .= launchValue "default-fixture","Alternate" .= launchValue "alternate-fixture"]]))
    failedStart<-newEmptyMVar
    rejectStart<-newEmptyMVar
    finishFirst<-newEmptyMVar
    launches<-newIORef []
    grants<-newIORef []
    deliveries<-newIORef []
    let caps=AH.Capabilities False False False []
        acquire _ owner launch endpoints _ _ _ _=do
          let executable=Provider.executable launch
              tokens=[T.pack token | endpoint<-endpoints,(key,token)<-Provider.environment (ProviderAgent.endpointLaunch endpoint),
                key=="THC_EDIT_MCP_TOKEN"]
          token<-case tokens of [value]->pure value; _->error "No bearer for acquiring provider"
          modifyIORef' grants (++[(owner,token)])
          modifyIORef' launches (++[executable])
          if executable=="default-fixture" then putMVar failedStart () >> takeMVar rejectStart >> pure (Left "Fixture startup refused.")
          else pure (Right (AH.AgentDriver root "queue-fixture" caps (const (pure (Right caps)))
            (\turn queryMessage _ submission->do
              admitted<-STM.atomically (Provider.claimProviderSubmission submission)
              unless admitted (error "Queue fixture submission expired")
              let text=AH.messageText queryMessage
              modifyIORef' deliveries (++[(executable,text)])
              if text=="first ordered query" then pure (Right (Provider.ProviderTurn turn
                (Provider.ProviderReply (tryReadMVar finishFirst) (takeMVar finishFirst) (pure ())) (pure ())))
              else completedTurn turn (pure (Right emptyTurnResult)))
            (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering"))))
        await runtime label predicate desktop=do
          latest<-newIORef (summary desktop)
          result<-timeout 5000000 (loop latest desktop)
          case result of
            Just ready->pure ready
            Nothing->do
              observed<-readIORef latest
              launchCount<-length <$> readIORef launches
              deliveryCount<-length <$> readIORef deliveries
              error (label++"; latest (status, replying, queued): "++show observed++
                "; acquisitions: "++show launchCount++"; deliveries: "++show deliveryCount)
          where summary d=(classification (status d),agentReplying d,agentQueued d)
                classification notice
                  | "An agent operation is already pending." `T.isInfixOf` notice="control pending"
                  | "Primary provider changed" `T.isInfixOf` notice="provider changed"
                  | "Primary is preparing" `T.isInfixOf` notice="primary preparing"
                  | "draft kept" `T.isInfixOf` notice="draft kept"
                  | notice=="Conversation ready."="conversation ready"
                  | notice=="Agent configuration saved."="configuration saved"
                  | notice=="Query queued for preparation."="query queued"
                  | otherwise="other status" :: T.Text
                loop latest d=do
                  next<-Conversation.tickConversation runtime d
                  writeIORef latest (summary next)
                  ready<-predicate next
                  if ready then pure next else threadDelay 1000 >> loop latest next
        action runtime effects d=snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) d effects
        select runtime name d=do
          captured<-captureConversationOperation runtime d >>= either (error . T.unpack) pure
          action runtime [ConversationSessionAction (Session.ConfigureConversation
            (Session.operationReceipt captured) (Session.SelectProvider name))] d
        edit text=draftAt (newBuffer text) (Selection (T.length text) (T.length text))
        send runtime text=submit runtime QuerySubmit . edit text
        startupFailed d=maybe False ((=="Cannot start agent").dialogTitle) (dialog d)

    record<-newSessionRecord Nothing ["--",root]
    scoped "THC_EDIT_SESSION" (Just (sessionId record)) $
      withConversationAt (Just acquire) (Just AgentTranscript.presentConversation)
      (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
      let agents=conversationAgents runtime
          primary=AR.primaryAgent agents
          access=AR.agentAccess agents
      independent<-grantAgentAccess access primary
      showing<-action runtime [AgentAction "show" []] (initialDesktop (80,25))
      preparing<-select runtime "Default" showing
      waiting<-send runtime "first startup query" preparing
      check "query is initially captured behind disconnected options" (agentQueued waiting==1)
      connecting<-await runtime "queued query must start the disconnected provider" (\_->isJust <$> tryReadMVar failedStart) waiting
      check "starting a queued query keeps its original draft until provider delivery"
        (contents (composerBuffer connecting)=="first startup query")
      [(oldOwner,oldToken)]<-readIORef grants
      check "the gated startup has an authorized bearer" . (==Just primary) =<< resolveAgentAccess access oldToken
      queued<-send runtime "queued before failure" connecting
      check "new input is held during provider startup" (agentQueued queued==1)
      putMVar rejectStart ()
      refused<-await runtime "failed startup settles queued editor inputs" (pure . startupFailed) (edit "newer unsent draft" queued)
      check "failed acquisition revokes its own bearer" . (==Nothing) =<< resolveAgentAccess access oldToken
      check "failed acquisition preserves independent access" . (==Just primary) =<< resolveAgentAccess access independent
      let cleared=fst (handleEvent (V.EvKey V.KEsc []) refused)
      check "failed startup keeps the current draft and clears queued intent"
        (contents (composerBuffer cleared)=="newer unsent draft" && agentQueued cleared==0 && not (agentReplying cleared))

      switching<-select runtime "Alternate" cleared
      oldTarget<-send runtime "query during switch" switching
      switched<-await runtime "launch configuration switches" (pure . (=="Agent configuration saved.").status) oldTarget
      attempts<-readIORef launches
      check "switching launches keeps the captured draft for an explicit new submission"
        (contents (composerBuffer switched)=="query during switch" && agentQueued switched==0 &&
          attempts==["default-fixture"])
      selectingAgain<-select runtime "Alternate" switched
      first<-send runtime "first ordered query" selectingAgain
      running<-await runtime "first queued query reaches alternate provider" (\d->do
        sent<-readIORef deliveries
        pure (sent==[("alternate-fixture","first ordered query")] && T.null (contents (composerBuffer d)))) first
      second<-send runtime "second ordered query" running
      accepted<-await runtime "second query queues behind held first turn" (pure . (\d->
        agentQueued d==1 && T.null (contents (composerBuffer d)))) second
      check "connected queue does not deliver the second request before the first settles" .
        (==[("alternate-fixture","first ordered query")]) =<< readIORef deliveries
      putMVar finishFirst (Right emptyTurnResult)
      settled<-await runtime "queued requests complete in submission order" (\d->do
        sent<-readIORef deliveries
        pure (length sent==2 && not (agentReplying d) && agentQueued d==0)) accepted
      check "fresh alternate provider receives only explicit queries in order" .
        (==[("alternate-fixture","first ordered query"),("alternate-fixture","second ordered query")]) =<< readIORef deliveries
      check "sending the ordered queue consumes only accepted drafts" (T.null (contents (composerBuffer settled)))

      [_,(liveOwner,liveToken)]<-readIORef grants
      cancelled<-action runtime [AgentAction "cancel" []] settled
      check "ordinary cancellation preserves the live acquisition bearer" . (==Just primary) =<< resolveAgentAccess access liveToken
      target<-captureConversationSession runtime cancelled >>= either (error . T.unpack) pure
      replacement<-action runtime [ConversationSessionAction (Session.NewConversation (Session.conversationReceipt target))] cancelled
      check "explicit replacement revokes the outgoing bearer before startup completes" . (==Nothing) =<< resolveAgentAccess access liveToken
      replaced<-await runtime "replacement completes with the same session key" (\d->do
        issued<-readIORef grants
        pure (length issued==3 && not (agentReplying d))) replacement
      [_,_,(freshOwner,freshToken)]<-readIORef grants
      AR.publishProviderEvent agents oldOwner ProviderAgent.ProviderClosed
      AR.publishProviderEvent agents liveOwner ProviderAgent.ProviderClosed
      check "late close of an older acquisition preserves the new bearer" . (==Just primary) =<< resolveAgentAccess access freshToken
      check "replacement preserves independent access to the stable agent" . (==Just primary) =<< resolveAgentAccess access independent

      beforeInvalid<-captureConversationSession runtime replaced >>= either (error . T.unpack) pure
      let privateMarker="private-invalid-session"
      forM_ [privateMarker<>"\NULinvalid",privateMarker<>T.replicate 4096 "x"] $ \invalidId->do
        rejected<-action runtime [ConversationSessionAction (Session.ResumeConversation
          (Session.conversationReceipt beforeInvalid) invalidId)] replaced
        afterInvalid<-captureConversationSession runtime rejected >>= either (error . T.unpack) pure
        check "direct invalid Resume leaves the active session and its receipt intact"
          (not (agentReplying rejected) && Session.conversationReceipt afterInvalid==Session.conversationReceipt beforeInvalid)
        check "direct invalid Resume reports validation without echoing the private ID"
          ("4096" `T.isInfixOf` status rejected && not (privateMarker `T.isInfixOf` status rejected))
      check "direct invalid Resume does not revoke the current acquisition" . (==Just primary) =<< resolveAgentAccess access freshToken
      check "direct invalid Resume never starts a replacement" . (==3) . length =<< readIORef grants

      let catalogueFile=config </> "agents.json"
          reload d=do
            captured<-captureConversationOperation runtime d >>= either (error . T.unpack) pure
            pending<-action runtime [ConversationSessionAction (Session.ConfigureConversation
              (Session.operationReceipt captured) Session.ReloadProviderLaunches)] d
            await runtime "live launch catalogue reload completes"
              (pure . (=="Agent launch settings reloaded.") . status) pending
      savedCatalogue<-BS.readFile catalogueFile
      BL.writeFile catalogueFile (encode (object ["selected" .= ("Alternate"::T.Text),
        "launches" .= object ["Default" .= launchValue "default-fixture",
          "Alternate" .= launchValue "changed-elsewhere","Added" .= launchValue "new-in-another-editor"]]))
      refreshed<-reload replaced
      changedLaunch<-captureConversationOperation runtime refreshed >>= either (error . T.unpack) pure
      check "reload keeps the live launch without treating it as the externally edited saved launch"
        (Provider.executable (Session.operationProvider changedLaunch)=="alternate-fixture" &&
          Session.operationCurrentProviderName changedLaunch==Nothing &&
          Session.operationProviderNames changedLaunch==["Added","Alternate","Default"])
      BS.writeFile catalogueFile savedCatalogue
      restored<-reload refreshed
      matchingLaunch<-captureConversationOperation runtime restored >>= either (error . T.unpack) pure
      check "reload rediscovers an equal saved launch for the live provider"
        (Session.operationCurrentProviderName matchingLaunch==Just "Alternate")
      check "catalogue-only reload preserves the live acquisition" . (==Just primary) =<< resolveAgentAccess access freshToken

      let profileDraft=edit "keep my draft after disconnect" restored
          savedLaunch=Provider.ProviderLaunch "saved-after-disconnect" ["--fixture"] []
          waitForDisk=do
            catalogue<-decodeStrict' <$> BS.readFile (config </> "agents.json")
            if (catalogue >>= field "selected")==Just ("Saved"::T.Text) then pure ()
              else threadDelay 1000 >> waitForDisk
      profile<-captureConversationOperation runtime profileDraft >>= either (error . T.unpack) pure
      preparingSave<-action runtime [ConversationSessionAction (Session.ConfigureConversation
        (Session.operationReceipt profile) (Session.SaveProvider Session.EditLaunch "Saved" savedLaunch))] profileDraft
      queuedSave<-submit runtime QuerySubmit preparingSave
      check "query remains pending behind profile preparation" (agentQueued queuedSave==1)
      _<-timeout 5000000 waitForDisk >>= maybe (error "Profile write did not reach disk before disconnect") pure
      -- Provider events drain before the worker result is polled, even if the write finished.
      AR.publishProviderEvent agents freshOwner ProviderAgent.ProviderClosed
      disconnectedSave<-await runtime "persisted profile is adopted after provider disconnect"
        (pure . (=="Agent configuration saved.") . status) queuedSave
      afterSave<-captureConversationOperation runtime disconnectedSave >>= either (error . T.unpack) pure
      draftKept<-sameDraftRoot profileDraft disconnectedSave
      check "visible catalogue retains the committed profile and unchanged draft"
        (Session.operationCurrentProviderName afterSave==Just "Saved" && Session.operationProvider afterSave==savedLaunch &&
          Session.operationProviderNames afterSave==["Alternate","Default","Saved"] && draftKept && agentQueued disconnectedSave==0)
      check "profile adoption after disconnect does not start a provider" .
        (==["default-fixture","alternate-fixture","alternate-fixture"]) =<< readIORef launches

      restarted<-send runtime "restart for private form edit" disconnectedSave >>= await runtime "replacement provider is active"
        (\desktop->do started<-readIORef grants; pure (length started==4 && not (agentReplying desktop)))
      form<-captureConversationOperation runtime restarted >>= either (error . T.unpack) pure
      issued<-readIORef grants
      (formOwner,_)<-case reverse issued of latest:_->pure latest; []->fail "Missing provider for the open form"
      AR.publishProviderEvent agents formOwner ProviderAgent.ProviderClosed
      offline<-await runtime "provider disconnects while the edit form is open" (pure . (=="Agent disconnected.") . status) restarted
      let submittedEdit=Provider.ProviderLaunch "edited-offline" ["--kept"] []
          submitEdit desktop=action runtime [ConversationSessionAction (Session.ConfigureConversation
            (Session.operationReceipt form) (Session.SaveProvider Session.EditLaunch "Saved" submittedEdit))] desktop
      stale<-submitEdit offline {sessionAttachment=sessionAttachment offline+1}
      unchanged<-decodeStrict' <$> BS.readFile catalogueFile
      check "an edit from another display attachment is rejected before writing"
        ("expired" `T.isInfixOf` status stale &&
          (unchanged >>= field "launches" >>= field "Saved" >>= field "executable")==Just ("saved-after-disconnect"::T.Text))
      editAccepted<-submitEdit offline >>= await runtime "open edit saves after the captured provider disconnects"
        (pure . (=="Agent configuration saved.") . status)
      savedEdit<-captureConversationOperation runtime editAccepted >>= either (error . T.unpack) pure
      check "the disconnected edit retains the typed values" (Session.operationProvider savedEdit==submittedEdit)

    withConversationAt Nothing (Just AgentTranscript.presentConversation)
      (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
      shown<-action runtime [AgentAction "show" []] (initialDesktop (80,25))
      let draft=edit "no provider keeps this draft" shown
      requested<-submit runtime QuerySubmit draft
      refused<-await runtime "missing provider settles the submitted query" (pure . (\d->
        not (agentReplying d) && "provider plugin is unavailable" `T.isInfixOf` status d)) requested
      let source d=conversationSource =<< M.lookup "" (conversationViews d)
      untouched<-sameDraftRoot draft refused
      check "missing provider does not retain a query or write it to the transcript"
        (untouched && agentQueued refused==0 && source draft==source refused)
      captured<-captureConversationOperation runtime refused >>= either (error . T.unpack) pure
      check "missing provider does not leave conversation options busy" (Session.operationConfigurable captured)
  where
    scoped name value=bracket (lookupEnv name <* set name value) (set name) . const
    set name=maybe (unsetEnv name) (setEnv name)

launchCatalogueChecks :: IO ()
launchCatalogueChecks=bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $ do
    record<-newSessionRecord Nothing ["--",root]
    scoped "THC_EDIT_SESSION" (Just (sessionId record)) $
      C.withConsoles $ \consoles->do
        invoked<-newIORef []
        let directory=root </> "config" </> "thc-edit"
            path=directory </> "agents.json"
            malformed="{\"secret\":\"fixture-private-config"
            launch=Provider.ProviderLaunch "repaired-fixture" [] []
            retry=Provider.ProviderLaunch "pending-fixture" [] [("TOKEN","retry-fixture")]
            saved=encode (object ["selected" .= ("Repaired"::T.Text),"launches" .= object
              ["Repaired" .= object ["executable" .= Provider.executable launch]]])
            caps=AH.Capabilities False True False []
            acquire _ _ selected _ _ _ started _=do
              modifyIORef' invoked (++[(selected,AH.startResume started)])
              pure (Right (AH.AgentDriver root "remembered-fixture" caps (const (pure (Right caps)))
                (\turn _ _ submission->do
                  admitted<-STM.atomically (Provider.claimProviderSubmission submission)
                  unless admitted (error "Catalogue fixture submission expired")
                  completedTurn turn (pure (Right emptyTurnResult)))
                (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering"))))
            withRuntime=withConversationAt (Just acquire) (Just AgentTranscript.presentConversation)
              (Just ConversationInput.primaryInput) Nothing consoles root
            apply runtime effects d=snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) d effects
            target runtime d=captureConversationOperation runtime d >>= either (error . T.unpack) pure
            configure runtime selection d=do
              captured<-target runtime d
              apply runtime [ConversationSessionAction (Session.ConfigureConversation
                (Session.operationReceipt captured) selection)] d
            awaitCatalogue runtime label predicate d=timeout 5000000 (loop d) >>= maybe (error label) pure
              where loop current=do
                      next<-Conversation.tickConversation runtime current
                      if predicate next then pure next else threadDelay 1000 >> loop next
            initial=initialDesktop (80,25)
            unavailable d=not (agentReplying d) && "agents.json" `T.isInfixOf` status d
        createDirectoryIfMissing True directory
        withRuntime $ \runtime->do
          absent<-target runtime initial
          check "an absent launch catalogue retains the built-in default"
            (Session.operationProviderProblem absent==Nothing && Session.operationProviderNames absent==["Default"])
        resumePath<-(++".agent.json") <$> checkpointPath (sessionId record)
        createDirectoryIfMissing True (takeDirectory resumePath)
        let resumeRecord ident=encode (object
              ["provider" .= object ["executable" .= ("remembered-fixture"::T.Text)]
              ,"cwd" .= root,"sessionId" .= ident])
            readResume=withRuntime $ \runtime->do
              configured<-target runtime initial
              resume<-Conversation.captureConversationSession runtime initial >>= either (error . T.unpack) pure
              pure (configured,resume)
            defaultWithId ident (configured,resume)=
              Session.operationProviderProblem configured==Nothing &&
              Session.operationProviderNames configured==["Default"] &&
              Session.conversationResumeId resume==ident
#ifndef mingw32_HOST_OS
        createNamedPipe resumePath 0o600
        blockedResume<-timeout 2000000 readResume
        check "a resume sidecar pipe is ignored promptly without blocking the default launch"
          (maybe False (defaultWithId "") blockedResume)
        removeFile resumePath
#endif
        let oversizedResume=resumeRecord ("remembered-fixture"::T.Text)<>BL.replicate (1280*1024) 32
        BL.writeFile resumePath oversizedResume
        check "an oversized resume sidecar does not seed Resume or block the default launch" . defaultWithId "" =<< readResume
        check "startup leaves the oversized resume sidecar intact" . (==oversizedResume) =<< BL.readFile resumePath
        BL.writeFile resumePath (resumeRecord (T.replicate 4097 "x"))
        check "an oversized provider session ID does not seed Resume" . defaultWithId "" =<< readResume
        BL.writeFile resumePath (resumeRecord ("remembered-fixture"::T.Text))
        check "a valid resume record still seeds its private ID with the default launch intact" .
          defaultWithId "remembered-fixture" =<< readResume
        removeFile resumePath
        createDirectory path
        withRuntime $ \runtime->do
          unreadable<-target runtime initial
          check "an unreadable launch catalogue does not advertise the default"
            (isJust (Session.operationProviderProblem unreadable) && null (Session.operationProviderNames unreadable))
        removeDirectory path
#ifndef mingw32_HOST_OS
        createFileLink (directory </> "missing-launches.json") path
        withRuntime $ \runtime->do
          dangling<-target runtime initial
          check "a dangling configured link is unavailable"
            (isJust (Session.operationProviderProblem dangling) && null (Session.operationProviderNames dangling))
        removeFile path
        createNamedPipe path 0o600
        fifo<-timeout 2000000 $ withRuntime $ \runtime->target runtime initial
        check "a catalogue pipe is rejected promptly without a writer or fallback"
          (case fifo of
            Just blocked->maybe False (T.isInfixOf "regular file") (Session.operationProviderProblem blocked) &&
              null (Session.operationProviderNames blocked)
            Nothing->False)
        removeFile path
#endif
        let limit=1024*1024
            exactLimit=saved<>BL.replicate (limit-BL.length saved) 32
        BL.writeFile path (BL.snoc exactLimit 32)
        withRuntime $ \runtime->do
          oversized<-target runtime initial
          check "an oversized valid catalogue is unavailable without falling back"
            (maybe False (T.isInfixOf "1 MiB") (Session.operationProviderProblem oversized) &&
              null (Session.operationProviderNames oversized))
        BL.writeFile path exactLimit
        withRuntime $ \runtime->do
          atLimit<-target runtime initial
          check "the catalogue byte limit is inclusive"
            (Session.operationProviderProblem atLimit==Nothing && Session.operationProvider atLimit==launch)
          -- This launch is comfortably below the scalar budget but its JSON
          -- representation expands each control character to a six-byte escape.
          let expands=Provider.ProviderLaunch "fixture" [replicate (180*1024) '\x01'] []
          pending<-configure runtime (Session.SaveProvider Session.EditLaunch "Oversized" expands) initial
          rejected<-awaitCatalogue runtime "oversized catalogue save is rejected" (T.isInfixOf "1 MiB" . status) pending
          after<-target runtime rejected
          check "oversized encoded save keeps the current launch and the submitted retry"
            (Session.operationCurrentProviderName after==Just "Repaired" &&
              retryLaunch after==Just expands)
          check "oversized encoded save leaves the previous catalogue bytes intact" . (==exactLimit) =<< BL.readFile path
        BS.writeFile path malformed
        withRuntime $ \runtime->do
          shown<-apply runtime [AgentAction "show" []] initial
          invalid<-target runtime shown
          check "invalid settings reveal only a safe, actionable error and no fallback provider"
            (case Session.operationProviderProblem invalid of
              Just err->"reload" `T.isInfixOf` err && not ("fixture-private-config" `T.isInfixOf` err) &&
                null (Session.operationProviderNames invalid)
              Nothing->False)
          let draft=draftAt (newBuffer "keep my query") (Selection 2 5) shown
          requested<-submit runtime QuerySubmit draft
          refused<-awaitCatalogue runtime "invalid catalogue rejects Query" unavailable requested
          newRefused<-sessionMenuAction runtime AgentNew Nothing refused
          untouched<-sameDraftRoot draft newRefused
          check "Query and New preserve the draft while blocked" (untouched && unavailable newRefused)
          let hub=AR.agentHub (conversationAgents runtime)
          child<-AH.spawnAgent hub AH.Human (AH.SpawnSpec "Blocked" "Fixture task" root AH.Shared AH.Fresh Nothing Nothing)
          check "fresh child fails before provider startup with invalid settings"
            (either (T.isInfixOf "agents.json") (const False) child)
          check "invalid settings never acquire a fallback provider" . null =<< readIORef invoked

          attempted<-configure runtime (Session.SaveProvider Session.EditLaunch "Unsaved" retry) newRefused
          rejected<-awaitCatalogue runtime "failed save settles" unavailable attempted
          rejectedTarget<-target runtime rejected
          check "a failed save preserves entered launch settings"
            (retryLaunch rejectedTarget==Just retry)
          retryReload<-configure runtime Session.ReloadProviderLaunches rejected
          remained<-awaitCatalogue runtime "invalid file reload settles" unavailable retryReload
          remainedTarget<-target runtime remained
          check "failed reload preserves the retry and file bytes"
            (retryLaunch remainedTarget==Just retry)
          check "invalid file is never overwritten" . (==malformed) =<< BS.readFile path

          BL.writeFile path saved
          loading<-configure runtime Session.ReloadProviderLaunches remained
          loaded<-awaitCatalogue runtime "repaired launch catalogue reloads" ((=="Agent launch settings reloaded.").status) loading
          loadedTarget<-target runtime loaded
          check "reload selects the repaired profile and retains the unsaved retry"
            (Session.operationProviderProblem loadedTarget==Nothing && Session.operationCurrentProviderName loadedTarget==Just "Repaired" &&
              retryLaunch loadedTarget==Just retry)
          check "reloading neither writes nor starts a provider" . null =<< readIORef invoked
          check "reload leaves the repaired file bytes intact" . (==saved) =<< BL.readFile path
          sent<-submit runtime QuerySubmit loaded
          _<-awaitCatalogue runtime "repaired launch connects and submits the existing draft"
            (\d->not (agentReplying d) && T.null (contents (composerBuffer d))) sent
          check "only the repaired launch receives the query" . (==[(launch,Nothing)]) =<< readIORef invoked

        BS.writeFile path malformed
        withRuntime $ \runtime->do
          shown<-apply runtime [AgentAction "show" []] initial
          resumed<-sessionMenuAction runtime AgentResume (Just "remembered-fixture") shown
          _<-awaitCatalogue runtime "remembered concrete Resume succeeds" ((=="Conversation ready.").status) resumed
          check "saved Resume still uses its recorded concrete launch" .
            (==[(launch,Nothing),(launch,Just "remembered-fixture")]) =<< readIORef invoked
  where
    scoped name value=bracket (lookupEnv name <* set name value) (set name) . const
    set name=maybe (unsetEnv name) (setEnv name)

namedLaunchChecks :: IO ()
namedLaunchChecks=bracket temporary removePathForcibly $ \root->
  bracket (lookupEnv "XDG_CONFIG_HOME" <* setEnv "XDG_CONFIG_HOME" root) restoreConfig $ \_->
  C.withConsoles $ \consoles->do
    let directory=root </> "thc-edit"
        file=directory </> "agents.json"
        originalLaunch=Provider.ProviderLaunch "original" ["--stdio"] [("TOKEN","fixture-value")]
        initial=initialDesktop (80,25)
        withRuntime=withConversationAt Nothing (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root
        save runtime values=humanMenuAction runtime AgentOptions (Just values)
        current runtime d=captureConversationOperation runtime d >>= either (error . T.unpack) pure
        submitLaunch runtime d captured selection=snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) d
          [ConversationSessionAction (Session.ConfigureConversation (Session.operationReceipt captured) selection)]
        awaitRetry runtime d=timeout 5000000 (loop d) >>= maybe (error "Launch retry was not retained") pure
          where
            loop desktop=do
              next<-Conversation.tickConversation runtime desktop
              target<-captureConversationOperation runtime next
              case target of
                Right captured | isJust (Session.operationProviderRetry captured)->pure (next,captured)
                _->threadDelay 1000 >> loop next
        awaitNotice runtime notice d=timeout 5000000 (loop d) >>= maybe (error ("Missing launch notice: "++T.unpack notice)) pure
          where
            loop desktop=do
              next<-Conversation.tickConversation runtime desktop
              if notice `T.isInfixOf` status next then pure next else threadDelay 1000 >> loop next
        expectedRetry=Provider.ProviderLaunch "unsaved" ["--keep"] [("TOKEN","unsaved-value")]
    createDirectoryIfMissing True directory
    let flat=encode (object ["executable" .= ("original"::T.Text),"arguments" .= (["--stdio"]::[T.Text]),
          "environment" .= object ["TOKEN" .= ("fixture-value"::T.Text)]])
    BL.writeFile file flat
    withRuntime $ \first->withRuntime $ \second->do
      shown<-humanMenuAction first Conversation Nothing initial
      let draft=draftAt (newBuffer "keep my unsent draft") (Selection 2 9) shown
      loaded<-current first draft
      unchanged<-BL.readFile file
      check "existing flat launch is available without rewriting its file"
        (Session.operationProvider loaded==originalLaunch && Session.operationProviderNames loaded==["Default"] && unchanged==flat)
      alternate<-save first ["Alternate","alternate","[\"--acp\"]","{}"] draft
      _<-save second ["Independent","independent","[]","{}"] initial
      restored<-save first ["Default"] alternate
      restoredDraft<-sameDraftRoot draft restored
      selected<-current first restored
      check "switching restores all original launch values and keeps the unsent draft"
        (Session.operationProvider selected==originalLaunch && restoredDraft &&
         Session.operationProviderNames selected==["Alternate","Default","Independent"])
      withConversationMenuOwners (Just first) $ \forms menuOwner->do
        let effects=SidebarHost.sidebarEffects forms (MenuHost.menuEffects menuOwner (conversationEffects first (\desktop _->pure (False,desktop))))
            act (desktop,requests)=snd <$> effects desktop requests
            tick desktop=MenuHost.tickMenus menuOwner effects desktop >>= SidebarHost.tickSidebar forms effects >>= Conversation.tickConversation first
            awaitForm title d=timeout 5000000 (loop d) >>= maybe (error ("Missing removal form: "++T.unpack title)) pure
              where
                loop desktop=do
                  next<-tick desktop
                  if (dialogTitle <$> dialog next)==Just title then pure next else threadDelay 1000 >> loop next
            choose label desktop=case dialog desktop of
              Just dg | [ListBox fieldPrompt options _]<-fields dg,
                        index:_<-[n | (n,value)<-zip [0..] options,value==label]->
                act (runCommand DialogAccept desktop {dialog=Just dg {fields=[ListBox fieldPrompt options index]}})
              _->error "Missing removal choice"
        beforeCancel<-BL.readFile file
        metadata<-HideMenu.menuSnapshot (MenuHost.menuContributions menuOwner)
        launched<-act (runCommand AgentOptions restored {contributedMenus=metadata,menusActive=True})
        options<-awaitForm "Agents" launched
        candidates<-choose "Remove saved launch…" options >>= awaitForm "Remove saved launch"
        confirmation<-choose "Alternate" candidates >>= awaitForm "Remove saved launch?"
        let masked audience desktop=not ("Alternate" `T.isInfixOf` TE.decodeUtf8 (BL.toStrict (encode (dialogSemantics audience desktop))))
        check "candidate and confirmation names stay private to guests and streamer mode"
          (all (masked GuestSemantics) [candidates,confirmation] &&
           all (\desktop->masked OwnerSemantics desktop {streamerMode=True}) [candidates,confirmation])
        cancelled<-act (runCommand DialogCancel confirmation)
        afterCancel<-BL.readFile file
        check "Cancelling removal preserves the saved catalogue exactly"
          (dialog cancelled==Nothing && beforeCancel==afterCancel)
      _<-save second ["Independent"] initial
      activeRefused<-submitLaunch first restored selected (Session.RemoveProvider "Default") >>=
        awaitNotice first "current launch cannot be removed"
      afterRefusal<-current first activeRefused
      check "removal may not delete the current launch even when another editor changed the saved default"
        (Session.operationProvider afterRefusal==originalLaunch &&
         "Default" `notElem` Session.operationRemovableProviderNames afterRefusal &&
         "Default" `elem` Session.operationProviderNames afterRefusal)
      secondDefault<-save second ["Default"] initial
      secondChanged<-save second ["Default","changed","[]","{}"] secondDefault
      pendingEdit<-submitLaunch first restored selected (Session.SaveProvider Session.EditLaunch "Default" expectedRetry)
      (rejected,retry)<-awaitRetry first pendingEdit
      stillDrafted<-sameDraftRoot restored rejected
      check "conflicting launch edit preserves the submitted values and private draft"
        (retryLaunch retry==Just expectedRetry && retryName retry==Just "Default" &&
         Session.operationCurrentProviderName retry==Nothing && stillDrafted &&
         "changed in another editor" `T.isInfixOf` status rejected && "Save under a new name" `T.isInfixOf` status rejected)

      _<-save second ["Default","changed-again","[\"--latest\"]","{\"TOKEN\":\"new-value\"}"] secondChanged
      pendingSelection<-submitLaunch first rejected retry (Session.SelectProvider "Default")
      (rejectedSelection,retrySelection)<-awaitRetry first pendingSelection
      check "a second concurrent change rejects selection without losing the unsaved launch"
        (retryLaunch retrySelection==Just expectedRetry && retryName retrySelection==Just "Default" &&
         "changed in another editor" `T.isInfixOf` status rejectedSelection)
      reviewedChange<-save first ["Default"] rejectedSelection
      currentAndRetry<-current first reviewedChange
      check "selecting the newly saved launch retains the conflicting edit separately"
        (Session.operationCurrentProviderName currentAndRetry==Just "Default" &&
         Provider.executable (Session.operationProvider currentAndRetry)=="changed-again" &&
         retryLaunch currentAndRetry==Just expectedRetry && retryMode currentAndRetry==Just Session.CreateLaunch)
      mode<-maybe (fail "Missing retry save mode") pure (retryMode currentAndRetry)
      pendingOverwrite<-submitLaunch first reviewedChange currentAndRetry (Session.SaveProvider mode "Default" expectedRetry)
      (rejectedOverwrite,overwriteRetry)<-awaitRetry first pendingOverwrite
      check "reopening a retry does not authorize overwriting the newly saved launch"
        (retryLaunch overwriteRetry==Just expectedRetry && "already saved" `T.isInfixOf` status rejectedOverwrite)

      selectedAlternate<-save second ["Alternate"] secondChanged
      updatedAlternate<-save second ["Alternate","new-alternate","[]","{}"] selectedAlternate
      independent<-save second ["Independent"] updatedAlternate
      removal<-submitLaunch first rejectedOverwrite overwriteRetry (Session.RemoveProvider "Alternate")
      staleRemoval<-awaitNotice first "changed in another editor" removal
      fresh<-current first staleRemoval
      check "a stale removal preserves both the updated target and the retry"
        ("Alternate" `elem` Session.operationProviderNames fresh && retryLaunch fresh==Just expectedRetry)
      savedDefault<-save second ["Alternate"] independent
      blocked<-submitLaunch first staleRemoval fresh (Session.RemoveProvider "Alternate") >>=
        awaitNotice first "saved default cannot be removed"
      reviewed<-current first blocked
      check "a concurrent selection makes the new saved default ineligible for removal"
        ("Alternate" `notElem` Session.operationRemovableProviderNames reviewed)
      _<-save second ["Independent"] savedDefault
      removed<-submitLaunch first blocked reviewed (Session.RemoveProvider "Alternate") >>=
        awaitNotice first "Saved launch removed."
      afterRemoval<-current first removed
      rawRemoval<-decodeStrict' <$> BS.readFile file
      check "removal retains the independent saved default, other launches, and the full retry"
        (retryLaunch afterRemoval==Just expectedRetry &&
         Session.operationProviderNames afterRemoval==["Default","Independent"] &&
         (rawRemoval >>= field "selected")==Just ("Independent"::T.Text))

      savedCopy<-save first ["Draft Copy","unsaved","[\"--keep\"]","{\"TOKEN\":\"unsaved-value\"}"] removed
      selectedCopy<-current first savedCopy
      keptDraft<-sameDraftRoot restored savedCopy
      saved<-decodeStrict' <$> BS.readFile file
      let launches=saved >>= field "launches"
      check "Save As commits the full retried launch and preserves the newer file and composer draft"
        (Session.operationProvider selectedCopy==expectedRetry && Session.operationCurrentProviderName selectedCopy==Just "Draft Copy" &&
         not (isJust (Session.operationProviderRetry selectedCopy)) && keptDraft &&
         (launches >>= field "Default" >>= field "executable")==Just ("changed-again"::T.Text) &&
         (launches >>= field "Default" >>= field "environment" >>= field "TOKEN")==Just ("new-value"::T.Text) &&
         (launches >>= field "Draft Copy" >>= field "environment" >>= field "TOKEN")==Just ("unsaved-value"::T.Text))

    BL.writeFile file flat
    withRuntime $ \first->withRuntime $ \second->do
      before<-current first initial
      _<-save second ["Default","other-editor","[]","{}"] initial
      pending<-submitLaunch first initial before (Session.SaveProvider Session.EditLaunch "Default" expectedRetry)
      (rejected,_)<-awaitRetry first pending
      chooser<-humanMenuAction first AgentOptions Nothing rejected
      check "even a single saved launch remains selectable beside the private retry"
        (case dialog chooser of
          Just dg | PluginChoiceForm{}<-purpose dg->case fields dg of
            [ListBox _ choices _]->"Use Default" `elem` choices
            _->False
          _->False)
    BL.writeFile file flat
    withRuntime $ \runtime->do
      original<-current runtime initial
      check "a persisted single launch is distinct from the built-in default"
        (not (Session.operationProviderVirtualDefault original))
      collision<-submitLaunch runtime initial original (Session.SaveProvider Session.CreateLaunch "default" expectedRetry)
      (rejected,retry)<-awaitRetry runtime collision
      check "Add rejects a case-insensitive collision and retains create intent and inputs"
        ("already saved" `T.isInfixOf` status rejected && retryMode retry==Just Session.CreateLaunch &&
          retryLaunch retry==Just expectedRetry && Session.operationCurrentProviderName retry==Just "Default")
      duplicate<-submitLaunch runtime rejected retry (Session.SaveProvider Session.CreateLaunch "Default" expectedRetry)
      (stillRejected,_)<-awaitRetry runtime duplicate
      unchanged<-BS.readFile file
      check "retrying Add with the exact current name cannot overwrite that launch"
        ("already saved" `T.isInfixOf` status stillRejected && unchanged==BL.toStrict flat)
      added<-save runtime ["Fresh","fresh-provider","[]","{}"] stillRejected
      selectedFresh<-current runtime added
      saved<-decodeStrict' <$> BS.readFile file
      let stored=saved >>= field "launches"
      check "Add activates its own settings and keeps the original launch credentials"
        (Session.operationCurrentProviderName selectedFresh==Just "Fresh" &&
          (saved >>= field "selected")==Just ("Fresh"::T.Text) &&
          (stored >>= field "Fresh" >>= field "executable")==Just ("fresh-provider"::T.Text) &&
          (stored >>= field "Fresh" >>= field "environment")==Just (object []) &&
          (stored >>= field "Default" >>= field "environment" >>= field "TOKEN")==Just ("fixture-value"::T.Text))
  where restoreConfig=maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME")
