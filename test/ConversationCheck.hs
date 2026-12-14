-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE CPP, OverloadedStrings #-}
-- |
-- Module      : ConversationCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : CPP, OverloadedStrings

module ConversationCheck (checks, composerCodeChecks, draftReceiptChecks, completionOrderChecks, modelChoiceChecks, questionInsertionChecks, resumePreservationChecks, resumePersistenceChecks, namedLaunchChecks, launchCatalogueChecks, agentDirectoryChecks, disconnectedQueueChecks, withConversationMenusFixture, humanMenuAction) where
import AgentHubCheck (completedTurn,emptyTurnResult)
import qualified Hide.Plugin.ConversationSession as Session
import qualified Hide.Plugin.Provider as Provider
import qualified Hide.Plugin.Agent as ProviderAgent
import qualified Hide.Plugin.Session as ProviderPlugin
import qualified Hide.AgentUI
import AllocationProfile (AllocationProfile, withinBudget)

import EditorFixture (questionReply,agentSettingsReply,withEditorFixture,withEditorBodyFixture,sameBufferVersions)
import qualified Hide.Plugin.Window as W
import qualified Data.Vector as Vec
import Hide.TextPresentation (withTextPresentation,textPresentationEffects,tickTextPresentation,TextPresentation)
import qualified Hide.Conversation as Conversation
import qualified Hide.Warden as Warden
import qualified Hide.WardenRuntime as WardenRuntime
import qualified Hide.Plugin.SystemOne as SystemOne
import qualified Hide.SystemOne as SystemOneOwner
import qualified Hide.Plugin.Menu as HideMenu
import qualified Hide.Plugin.Editor as Editor
import Hide.AgentSidebarTypes (DirectoryRequest(..))
import qualified Hide.Plugin.AgentDirectory as AgentDirectory
import MCPPermissionsCheck (settleDialog)
import qualified Hide.Plugin.Tool as Tool
import qualified Hide.QuestionTools as QuestionTools
import qualified Hide.Plugin.Questions as Questions
import SourceWindowFixture (sourceFixtureBuffer)
import Control.Concurrent (threadDelay)

import Control.Concurrent.Async (withAsync,wait,cancel,poll)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar, tryReadMVar)
import qualified Control.Concurrent.STM as STM
import Control.Exception (IOException, bracket, evaluate, finally, try)
import Control.DeepSeq (force)
import Control.Monad (unless, when, forM_, foldM, void)
import Data.Aeson hiding (Number)
import Data.Aeson.Types (parseMaybe)
import qualified Data.Aeson.Key as K
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Maybe (mapMaybe, fromMaybe, listToMaybe, isJust)
import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime, minutesToTimeZone, addUTCTime)
import Data.List (find,findIndex,mapAccumL)
import Data.IORef (newIORef,writeIORef,readIORef,modifyIORef',atomicModifyIORef')
import GHC.Conc (getAllocationCounter)
import GHC.Stack (HasCallStack,callStack,prettyCallStack)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Graphics.Vty as V
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>),takeDirectory)
import System.IO (hClose,openTempFile)
#ifndef mingw32_HOST_OS
import Control.Concurrent.Async (Async)
import System.IO (hFlush)
import Control.Concurrent.MVar (MVar, isEmptyMVar)
import qualified Hide.Plugin.Command as Command
import Hide.Plugin.Input (InputDeclaration(..))
import Hide.Plugin.ConversationInput (ChildInputServices(..),PrimaryInputServices(..))
import System.Process (withCreateProcess, proc, CreateProcess(..), StdStream(..), waitForProcess)
import System.Exit (ExitCode(..))
import System.Posix.Files (createNamedPipe)
import qualified System.Posix.IO as Posix
#endif
import System.Info (os)
import System.Timeout (timeout)
import Hide.Render (snapshot, renderCursor)
import Hide.Font (loadFont)
import qualified Hide.ScreenCapture as ScreenCapture
import Hide.Buffer
import Hide.BufferReads (windowReadTarget,captureWindow)
import Hide.BufferReadServices (windowPage)
import qualified Hide.Plugin.WindowRead as WR
import qualified Hide.Plugin.BufferRead as BufferRead
import qualified Hide.App as App
import Hide.GuestAccess (guestCommandAllowed,guestCommandAllowedIn,guestEffectsAllowed,protectedBuffer,readableAt,sanitizedPreparedContent)
import Hide.Accessibility (SemanticAudience(..),dialogSemantics)
import qualified Hide.AgentTranscript as AgentTranscript
import Hide.Plugin.Transcript (BodyItemId(..))
import qualified Hide.ConversationInput as ConversationInput
import qualified Hide.ConversationMenus as ConversationMenus
import qualified Hide.ConversationChoices as ConversationChoices
import Hide.Autocomplete (withAutocomplete)
import qualified Hide.AgentDirectoryHost as AgentDirectoryHost
import Hide.DocumentationHost (withDocsCommands)
import qualified Hide.MenuCommands as MenuHost
import qualified Hide.SidebarCommands as SidebarHost
import Hide.Conversation hiding (tickConversation)
import Hide.SessionServices
import qualified Hide.BuildJobs as Jobs
import qualified Hide.Build as Build
import qualified Hide.Terminal as Terminal
import qualified Hide.Consoles as C
import qualified Hide.AgentHub as AH
import qualified Hide.AgentRuntime as AR
import Hide.Files
import Hide.Plugin.BufferHost (captureVersion,versionCurrent)
import Hide.Sidebar
import qualified Hide.MCPPermissions as Permissions
import Hide.Model hiding (prompt)
import Hide.Commands (configuredBindings)
import Hide.Markdown (renderMarkdown)
import Hide.Syntax (Style(..),StyledText,StyledRow(..),Sigils(..),styledText,styledContents,styledLength,splitStyledText,graphemeText)
import Hide.Terminal (terminalAvailable)
import Hide.Session (checkpointPath,newSessionRecord,sessionId)
import Hide.AgentAccess (grantAgentAccess,resolveAgentAccess)
import Hide.Recovery (writeCheckpoint,readCheckpoint)

draftBuffer :: Buffer -> Desktop -> Desktop
draftBuffer b d=setComposerInput b (composerSelection d) (composerFocused d) d

draftAt :: Buffer -> Selection -> Desktop -> Desktop
draftAt b selected d=setComposerInput b selected True d

-- Exercise the real plugin declarations through the existing menu/form owners.
-- A lifecycle call completes on its own typed host request, independently of
-- provider startup, HUD text and another check's resources. Resume inspection
-- alone starts no provider; its returned form is private even after scope end.
sessionMenuAction :: ConversationState -> Command -> Maybe T.Text -> Desktop -> IO Desktop
sessionMenuAction runtime command value=humanMenuAction runtime command (fmap (:[]) value)

humanMenuAction :: ConversationState -> Command -> Maybe [T.Text] -> Desktop -> IO Desktop
humanMenuAction runtime command value=withHumanMenuAction runtime command value (runCommand command)

-- Scope the actual first-party declarations for pure menu/protocol checks too.
-- Nothing omits only the conversation interpreter; metadata still comes from
-- the same live plugin registrations as the worker-backed action checks.
withConversationMenusFixture :: Maybe ConversationState -> Desktop -> (Desktop -> IO a) -> IO a
withConversationMenusFixture runtime original use=withConversationMenuOwners runtime $ \_ menuOwner->do
  metadata<-HideMenu.menuSnapshot (MenuHost.menuContributions menuOwner)
  use original {contributedMenus=metadata,menusActive=True,agentMenuRefs=MenuHost.menuAgentReferences menuOwner}

withConversationMenuOwners :: Maybe ConversationState -> (SidebarHost.SidebarHost -> MenuHost.MenuHost -> IO a) -> IO a
withConversationMenuOwners runtime use=SidebarHost.withSidebarCommands $ \forms->withDocsCommands $ \docs->
  (maybe (MenuHost.withMenuCommands docs) (MenuHost.withConversationMenuCommands docs) runtime) $ \menuOwner->
  ConversationMenus.withConversationMenus (SidebarHost.sidebarCapabilities forms)
    (MenuHost.menuSidebarCapabilities menuOwner forms) SidebarHost.sidebarConversation SidebarHost.sidebarConversationOperation SidebarHost.SidebarConversation HideMenu.cancelConversationAction (use forms menuOwner)

withHumanMenuAction :: ConversationState -> Command -> Maybe [T.Text] -> (Desktop -> (Desktop,[Effect])) -> Desktop -> IO Desktop
withHumanMenuAction runtime command value invoke original=withConversationMenuOwners (Just runtime) $ \forms menuOwner->do
      result<-newIORef False
      let core d requests=do
            changed<-conversationEffects runtime (\desktop _->pure (False,desktop)) d requests
            when (any lifecycle requests) (writeIORef result True)
            pure changed
          lifecycle (AgentAction "cancel" [])=True
          lifecycle ConversationSessionAction{}=True
          lifecycle _=False
          effects=SidebarHost.sidebarEffects forms (MenuHost.menuEffects menuOwner core)
          tick d=MenuHost.tickMenus menuOwner effects d >>= SidebarHost.tickSidebar forms effects >>= Conversation.tickConversation runtime
          submitted d=do
            next<-tick d
            completed<-readIORef result
            if completed then pure next else threadDelay 1000 >> submitted next
          opened d=do
            next<-tick d
            case dialog next of
              Just dg | (case purpose dg of PluginInputForm{}->True;PluginInputsForm{}->True;PluginChoiceForm{}->True;_->False)->pure next
              _->threadDelay 1000 >> opened next
          bounded label action=timeout 5000000 action >>= maybe (error ("Session menu did not complete: "++label)) pure
          act (d,requests)=snd <$> effects d requests
      metadata<-HideMenu.menuSnapshot (MenuHost.menuContributions menuOwner)
      let initial=original {contributedMenus=metadata,menusActive=True,agentMenuRefs=MenuHost.menuAgentReferences menuOwner}
      queued<-act (invoke initial)
      if command `elem` [AgentNew,Conversation,AgentCancel] then bounded "Conversation action" (submitted queued) else do
        form<-bounded ("Form for "++show command) (opened queued)
        case value of
          Nothing->pure form
          Just values->do
            editForm<-case (command,dialog form,values) of
              (AgentOptions,Just dg,_) | PluginChoiceForm{}<-purpose dg,length values>=3->
                act (runCommand DialogAccept (form {dialog=Just dg {fields=
                  [ListBox label choices 0 | ListBox label choices _<-fields dg]}})) >>= bounded "Agent edit form" . opened
              _->pure form
            let fill dg=dg {fields=case (fields dg,values) of
                  ([ListBox label options _],[name]) | command==AgentOptions->
                    [ListBox label options (case [index | (index,option)<-zip [0..] options,option=="Use "<>name] of
                      index:_->index
                      []->error "Missing named agent launch")]
                  ([ListBox label options _],scope:_)->[ListBox label options (if scope=="global" then 0 else 1)]
                  (initialName:inputs,[commandText,argv,env]) | command==AgentOptions->initialName:zipWith inputValue inputs [commandText,argv,env]
                  (inputs,_)->zipWith inputValue inputs values}
                inputValue (Input label _ _) text=SelectedInput label text (Selection (T.length text) (T.length text))
                inputValue (SelectedInput label _ _) text=SelectedInput label text (Selection (T.length text) (T.length text))
                inputValue existing _=existing
                typed=editForm {dialog=fmap fill (dialog editForm)}
                expectedLaunch=case values of
                  [commandText,argv,env]->Just (Nothing,commandText,argv,env)
                  [name,commandText,argv,env]->Just (Just name,commandText,argv,env)
                  _->Nothing
                adopted d=do
                  next<-tick d
                  captured<-captureConversationOperation runtime next
                  case captured of
                    Right target | command==AgentOptions,Just (name,commandText,argv,env)<-expectedLaunch
                      ,Right expectedArguments<-eitherDecodeStrict' (TE.encodeUtf8 argv)
                      ,Right expectedEnvironment<-eitherDecodeStrict' (TE.encodeUtf8 env)
                      ,let expected=Provider.ProviderLaunch (T.unpack (T.strip commandText)) expectedArguments (M.toList expectedEnvironment)
                      ,Session.operationProvider target==expected,Session.operationConfigurable target,not (Session.operationProviderRetry target)
                      ,maybe True (\selected->Session.operationProviderName target==Just selected) name->pure next
                    Right target | command==AgentOptions,[name]<-values,Session.operationProviderName target==Just name,
                      Session.operationConfigurable target,not (Session.operationProviderRetry target)->pure next
                    Right _ | command==AgentGuidance,_:expectedPath:_<-values
                      ,(filePath <$> (documentFile =<< activeDocument next))==Just (T.unpack expectedPath)->pure next
                    _->threadDelay 1000 >> adopted next
            accepted<-act (runCommand DialogAccept typed)
            admitted<-bounded "Conversation form submission" (submitted accepted)
            if command `elem` [AgentOptions,AgentGuidance] then bounded "Conversation operation adoption" (adopted admitted) else pure admitted

-- Keep the existing menu/form owners alive across both dropdown levels.
withChoiceMenus :: ConversationState -> Desktop
  -> ((Desktop -> IO Desktop) -> ((Desktop,[Effect]) -> IO Desktop) -> Desktop -> IO a) -> IO a
withChoiceMenus runtime original use=SidebarHost.withSidebarCommands $ \forms->withDocsCommands $ \docs->
  MenuHost.withConversationMenuCommands docs runtime $ \menuOwner->withAutocomplete Nothing Nothing [] Nothing (startingDirectory original) $ \autocomplete->
  ConversationChoices.withConversationChoices (SidebarHost.sidebarCapabilities forms) (MenuHost.menuSidebarCapabilities menuOwner forms)
    (AgentDirectoryHost.agentDirectory (AR.agentHub (conversationAgents runtime)) autocomplete) SidebarHost.sidebarSelectedAgent SidebarHost.SidebarAgent $ do
      let effects=SidebarHost.sidebarEffects forms (MenuHost.menuEffects menuOwner (conversationEffects runtime (\desktop _->pure (False,desktop))))
          tick desktop=MenuHost.tickMenus menuOwner effects desktop >>= SidebarHost.tickSidebar forms effects >>= Conversation.tickConversation runtime
          act (desktop,requests)=snd <$> effects desktop requests
      metadata<-HideMenu.menuSnapshot (MenuHost.menuContributions menuOwner)
      use tick act original {contributedMenus=metadata,menusActive=True,agentMenuRefs=MenuHost.menuAgentReferences menuOwner}

modelChoiceChecks :: IO ()
modelChoiceChecks=withEditorFixture "" (initialDesktop (100,35)) $ \fixture->
  SidebarHost.withSidebarCommands $ \forms->withDocsCommands $ \docs->
  MenuHost.withMenuCommands docs $ \menuOwner->
  ConversationChoices.withConversationChoices (SidebarHost.sidebarCapabilities forms)
    (MenuHost.menuSidebarCapabilities menuOwner forms) directory SidebarHost.sidebarSelectedAgent SidebarHost.SidebarAgent $ do
      metadata<-HideMenu.menuSnapshot (MenuHost.menuContributions menuOwner)
      let mounted=fixture {contributedMenus=metadata,menusActive=True,
            agentSettings=[AgentSetting "model" "Model" "model" "first" [("first","First"),("second","Second")]]}
          clickTitle d=let rect=agentTitleRect d (fromMaybe (error "conversation window") (activeWindow d))
            in handleEvent (V.EvMouseDown (left rect) (top rect) V.BLeft []) d
          toolsAction=case [command | (index,("Tools",_,_))<-zip [0..] menus,
                            MenuItem "Conversation model…" _ command<-menuItemsFor mounted index] of
            [command]->command
            _->error "Conversation model menu contribution"
      check "idle settings are available in Tools and open from the title"
        (commandEnabled mounted AgentChoose && commandEnabled mounted toolsAction &&
          case (toolsAction,snd (clickTitle mounted)) of
            (RegisteredMenu ref _,[InvokeMenu selected HideMenu.HumanMenu Nothing])->ref==selected
            _->False)
      forM_ [mounted {agentReplying=True},mounted {agentQueued=1}] $ \blocked->do
        let (clicked,effects)=clickTitle blocked
        check "active replies and queued queries disable conversation settings in Tools"
          (not (commandEnabled blocked AgentChoose) && not (commandEnabled blocked toolsAction))
        check "clicking the model during work explains when changes are available"
          (null effects && drag clicked==Nothing && "Wait for the agent's replies" `T.isPrefixOf` status clicked)
      let noChoices=mounted {agentSettings=[]}
      check "providers without choices keep a plain title and disable the Tools action"
        (conversationTitle noChoices=="Conversation" && not (commandEnabled noChoices toolsAction))
  where
    directory=AgentDirectory.AgentDirectory (pure []) (const (pure (Left "No agent"))) (const (pure (Left "No agent")))
      (pure Nothing) (\_ _->pure (Left "No completion provider"))

sameDraftRoot :: Desktop -> Desktop -> IO Bool
sameDraftRoot before after=captureVersion (composerBuffer before) >>= \version->versionCurrent version (composerBuffer after)

-- Input checks attach the authenticated token to their already-admitted
-- immutable body; setting ChatQuestion alone grants no editing authority.
questionOwner :: Int -> Desktop -> Desktop
questionOwner token desktop=desktop {conversationViews=M.adjust authorize "" (conversationViews desktop)}
  where
    body=fromMaybe (error "Missing inline question fixture body") (conversationBodySnapshot "" desktop)
    columns=maybe 1 (\window->max 1 (width (bounds window)-2)) (activeWindow desktop)
    authorize view=case conversationBody view of
      InstalledBody reference _->view {conversationBody=InstalledBody reference
        (Just (BodyControlReceipt body columns (wideSectionTitles desktop) Nothing (HostBodyControls (Just token) Nothing Nothing [])))}
      _->error "Missing inline question fixture lifetime"

editorEffect :: ChatSubmit -> Desktop -> Effect
editorEffect action d=SubmitEditor (fromMaybe (error "Missing editor mount") (activeEditorMount d))
  (if action==QuerySubmit then Editor.DefaultEditor else Editor.AlternateEditor) HideMenu.HumanMenu

submit :: ConversationState -> ChatSubmit -> Desktop -> IO Desktop
submit runtime action d=let (next,effects)=runCommand (SubmitChat action) d in
  snd <$> conversationEffects runtime (\value _->pure (False,value)) next effects

openChild :: ConversationState -> AH.AgentId -> Desktop -> IO Desktop
openChild runtime ident d=snd <$> conversationEffects runtime (\value _->pure (False,value)) d [AgentSidebarAction (ShowAgent ident)]

resumeMenuChecks :: IO ()
resumeMenuChecks=withEditorFixture "" (initialDesktop (100,35)) $ \primary->
  withEditorFixture "child" primary $ \fixtures->
  withConversationMenusFixture Nothing fixtures $ \mounted->do
    let bindings=either (error . T.unpack) id (configuredBindings []
          (M.singleton "terminal" (M.singleton "global" (M.singleton "hide.agents.resume" ["Ctrl+Shift+F11"]))))
        child=mounted {keyBindings=bindings}
        primaryView=selectConversationView "" "Primary" child
        toolsResume=case [cmd | (index,("Tools",_,_))<-zip [0..] menus,
                          MenuItem "Resume session…" _ cmd<-menuItemsFor primaryView index] of
          [cmd@RegisteredMenu{}]->cmd
          _->error "Missing registered Resume session menu item"
        shortcut=V.EvKey (V.KFun 11) [V.MCtrl,V.MShift]
        enabled d=menuCommandAvailable d toolsResume && menuCommandAvailable d AgentResume
        effects d=[snd (runCommand toolsResume d),snd (runCommand AgentResume d),snd (handleEvent shortcut d)]
    check "child view disables Resume in Tools and at command dispatch"
      (conversationTarget child=="child" && not (menuCommandAvailable child toolsResume) &&
       not (menuCommandAvailable child AgentResume) && all null (effects child))
    check "switching to Primary restores the same Resume menu and shortcut"
      (conversationTarget primaryView=="" && enabled primaryView && case (toolsResume,effects primaryView) of
        (RegisteredMenu reference _,actual)->all (==[InvokeMenu reference HideMenu.HumanMenu Nothing]) actual
        _->False)

-- Draft code is ordinary Markdown carried by the existing Buffer. Exercise
-- user edits and submitted/copy payloads, without depending on bubble artwork.
composerCodeChecks :: AllocationProfile -> IO ()
composerCodeChecks profile=do
  questionInsertionChecks profile
  resumeMenuChecks
  withEditorFixture "" (initialDesktop (100,35)) $ \primary->
    withEditorFixture "child" primary $ \fixtures->do
      let press key mods=fst . handleEvent (V.EvKey key mods)
          typeText text desktop=foldl (\d c->press (V.KChar c) [] d) desktop (T.unpack text)
          paste text=fst . handleEvent (V.EvPaste (TE.encodeUtf8 text))
          chat=(selectConversationView "" "Primary" fixtures) {agentSteering=True}
          toChat source=selectConversationView "" "Primary" source {conversationViews=conversationViews chat,editorDrafts=editorDrafts chat,pluginWindows=M.union (pluginWindows chat) (pluginWindows source),windows=windows source++windows chat}
          block=typeText "> " chat
          code=typeText "x = 1" block
          extended=paste "  y = 2\nz = 3" (press V.KEnter [] code)
          normal=typeText "Then explain it." (press V.KDown [] extended)
          draftText d=contents (composerBuffer d)
          isCodeChar (_,CodeStyle _ _)=True
          isCodeChar _=False
      check "greater-than-space creates code with a normal exit line" (composerInCode block && bufferLineCount (composerBuffer block)==2)
      let codeWindow=maybe (error "missing conversation window") id (activeWindow code)
          codeRect=composerRect code codeWindow
          clickedCode=fst (handleEvent (V.EvMouseDown (left codeRect+1) (top codeRect) V.BLeft []) code)
      check "clicking visible code edits its text rather than its hidden indentation"
        (draftText (typeText "Z" clickedCode)=="    xZ = 1\n")
      check "code creation is one undoable edit" (draftText (fst (runCommand Undo block))==">" && draftText (fst (runCommand Redo (fst (runCommand Undo block))))==draftText block)
      check "Enter extends code while Down leaves it for normal prose"
        ("    x = 1\n      y = 2\n    z = 3\nThen explain it."==draftText normal &&
         not (composerInCode normal) && any isCodeChar (renderMarkdown 80 (draftText normal)))
      let listCode=paste "line = 1" (typeText "> " (press V.KEnter [V.MShift] (typeText "- Inspect this:" chat)))
          fenceCode="    before\n    ```\n    after\n"
      check "submission preserves code after a list and embedded fence characters"
        (any isCodeChar (renderMarkdown 80 (composerMarkdown (draftText listCode))) &&
         "```" `T.isInfixOf` T.concat [fragment | pair@(fragment,_)<-renderMarkdown 80 (composerMarkdown fenceCode),isCodeChar pair] &&
         composerMarkdown "```hs\n    original indentation\n```\n"=="```hs\n    original indentation\n```\n")
      check "Control Enter keeps the configured opposite submit action inside code"
        (snd (handleEvent (V.EvKey V.KEnter [V.MCtrl]) extended)==[editorEffect SteerSubmit extended] &&
         snd (handleEvent (V.EvKey V.KEnter [V.MCtrl]) extended {chatSubmit=SteerSubmit})==[editorEffect QuerySubmit extended])
      let maps=either (error . show) id (configuredBindings [] M.empty)
          clickHint action desktop=case [r | (r,_,Left command)<-statusItemRects desktop,command==SubmitChat action] of
            r:_->snd (handleEvent (V.EvMouseDown (left r) (top r) V.BLeft []) desktop)
            []->error "missing code submission status action"
      forM_ [QuerySubmit,SteerSubmit] $ \chosen->forM_ [False,True] $ \replying->do
        let desktop=extended {keyBindings=maps,chatSubmit=chosen,agentReplying=replying}
            caption action=(if action==chosen then "" else "Ctrl+Enter ")<>
              (if action==SteerSubmit then "Steer" else if replying then "Queue query" else "Query")
        check "code status preserves both fixed submission captions with compiled bindings"
          (all (\action->any (\(label,target)->T.strip label==caption action && target==Just (Left (SubmitChat action))) (statusHints desktop)) [QuerySubmit,SteerSubmit])
        check "code status clicks keep query and steer ownership with compiled bindings"
          (clickHint QuerySubmit desktop==[editorEffect QuerySubmit extended] && clickHint SteerSubmit desktop==[editorEffect SteerSubmit extended] &&
           snd (handleEvent (V.EvKey V.KEnter [V.MCtrl]) desktop)==[editorEffect (if chosen==QuerySubmit then SteerSubmit else QuerySubmit) desktop])
      let unavailableCode=extended {agentSteering=False}
          (blockedCode,blockedEffects)=handleEvent (V.EvKey V.KEnter [V.MCtrl]) unavailableCode
      check "unavailable code steering preserves the draft and leaves its Query button clickable"
        (draftText blockedCode==draftText unavailableCode && null blockedEffects && status blockedCode==steeringUnavailable &&
         any (\(label,action)->"Steer unavailable" `T.isInfixOf` label && action==Nothing) (statusHints unavailableCode) &&
         clickHint QuerySubmit unavailableCode==[editorEffect QuerySubmit unavailableCode])
      forM_ [chat,extended] $ \desktop->do
        let quiet=desktop {keyBindings=maps,status=""}
            noted=quiet {status="Warden review limit reached for this task."}
        check "conversation status follows both submission hints"
          (activeConversation noted && statusHints noted==statusHints quiet++[(" | Warden review limit reached for this task.",Nothing)])
      let copied=fst (runCommand Copy (fst (runCommand SelectAll extended)))
          unwrapped=press V.KBS [] (press V.KHome [] code)
          backIn=press V.KBS [] (press V.KDown [] code)
      check "composer copy removes only Markdown markers and keeps code indentation" (clipboard copied=="x = 1\n  y = 2\nz = 3\n")
      check "backspace at code start unwraps and backspace from the exit line reenters" (draftText unwrapped=="x = 1\n" && composerInCode backIn && draftText backIn==draftText code)
      let sourceText="main = 1\n  helper = 2\n"
          source=fst (runCommand SelectAll (addDocument (Just (FileState "/project/Main.hs" Nothing)) (newBuffer sourceText) (initialDesktop (100,35))))
          sourceCopy=fst (runCommand Copy source)
          sourceCut=fst (runCommand Cut source)
          pasted=fst (runCommand Paste (toChat sourceCopy))
          nativePaste=paste sourceText (toChat sourceCopy)
          browserPaste=runCommand Paste (toChat sourceCopy) {browserFrontend=True}
          external=paste "plain replacement" (toChat sourceCopy)
          prosePaste=paste sourceText (typeText "Please inspect:" (toChat sourceCopy))
      check "copied and cut source paste as code through internal or native clipboard"
        (composerInCode pasted && draftText pasted==draftText nativePaste && activeText sourceCut=="" &&
         composerInCode (fst (runCommand Paste (toChat sourceCut))) &&
         clipboard sourceCopy==sourceText && "      helper = 2" `T.isInfixOf` draftText pasted)
      check "source paste is one undo step and separates existing prose"
        (T.null (draftText (fst (runCommand Undo pasted))) && "Please inspect:\n\n    main" `T.isPrefixOf` draftText prosePaste)
      check "browser paste still requests its clipboard and external text does not inherit code formatting"
        (snd browserPaste==[ReadBrowserClipboard] && draftText external=="plain replacement" && not (composerInCode external))
      let location=fst (runCommand CopyLocation (modifyActive (\w->w {selection=Selection 11 11}) (copyClipboard True "/project/Main.hs:2:3" sourceCopy)))
          locationPaste=fst (runCommand Paste (toChat location))
      check "Copy Location is one-based plain text even after copying source code"
        (clipboard location=="/project/Main.hs:2:3" && draftText locationPaste==clipboard location && not (composerInCode locationPaste) && lookup "Copy Location" (contextItems SourceContext)==Just CopyLocation)
      let child=selectConversationView "child" "Child" chat
          childCode=typeText "child = 1" (typeText "> " child)
          returned=selectConversationView "child" "Child" (selectConversationView "" "Primary" childCode)
          question=(questionOwner 1 chat) {chatQuestion=Just (ChatQuestion 1 "Answer?" [] Nothing (newBuffer "") (Selection 0 0) True),clipboard=sourceText,clipboardCode=Just sourceText}
          answered=typeText "> " question
          questionPaste=fst (runCommand Paste question)
      check "child code drafts survive switching conversations" (draftText returned==draftText childCode && composerInCode returned)
      check "inline question input stays plain text" (fmap (contents.questionBuffer) (chatQuestion answered)==Just "> " && fmap (contents.questionBuffer) (chatQuestion questionPaste)==Just (T.map (\c->if c=='\n' then ' ' else c) sourceText))
      let ignoredQuestion=fst (handleEvent (V.EvKey V.KEnter [V.MCtrl]) answered)
      check "inline question Control Enter preserves answer and separate draft"
        (chatQuestion ignoredQuestion==chatQuestion answered)
      unchanged<-captureVersion (composerBuffer answered)
      current<-versionCurrent unchanged (composerBuffer ignoredQuestion)
      check "inline question leaves the separate draft root unchanged" current
      putStrLn "composer code checks passed"


-- Normalization and the cap belong to the inserted fragment, with one Undo.
questionInsertionChecks :: AllocationProfile -> IO ()
questionInsertionChecks profile=do
  withEditorFixture "" (initialDesktop (100,35)) $ \prepared->do
    let ordinary=newBuffer "independent draft"
        chat=questionOwner 1 (draftBuffer ordinary prepared)
        question text sel=chat {chatQuestion=Just (ChatQuestion 1 "Answer?" [] Nothing (newBuffer text) sel True)}
        answer d=maybe (error "Missing inline answer") questionBuffer (chatQuestion d)
        pasted text d=fst (runCommand Paste d {clipboard=text})
        textOf=contents.answer
        expected source sel inserted=let (a,z)=ordered sel in
          T.take 4096 (T.map (\c->if c `elem` ['\n','\r','\t'] then ' ' else c) (T.take a source<>inserted<>T.drop z source))
        checkEdit source sel inserted result=do
          let wanted=expected source sel inserted
              undone=fst (runCommand Undo result)
              redone=fst (runCommand Redo undone)
          check "inline insertion keeps normalization and cap result" (textOf result==wanted)
          check "inline normalized/capped insertion is one Undo step" (textOf undone==source && textOf (fst (runCommand Undo undone))==source)
          check "inline insertion Redo restores the bounded answer" (textOf redone==wanted)
          receipt<-captureVersion ordinary
          current<-versionCurrent receipt (composerBuffer result)
          check "inline insertion does not borrow the ordinary draft" current
    let before="before"
        inserted="\nnext\tpart\r"
        initial=question before (Selection 6 6)
    checkEdit before (Selection 6 6) inserted (pasted inserted initial)
    checkEdit before (Selection 6 6) inserted (fst (handleEvent (V.EvPaste (TE.encodeUtf8 inserted)) initial))
    checkEdit before (Selection 6 6) inserted (fst (handleEvent (V.EvKey (V.KChar 'v') [V.MCtrl]) initial {clipboard=inserted}))
    checkEdit before (Selection 6 6) "\n" (fst (handleEvent (V.EvKey V.KEnter [V.MShift]) initial))
    let nonuniform=T.take 4096 (T.concat (replicate 500 "012α界e\x301\&😀XYZ"))
    forM_ [(Selection 0 0,"front"),(Selection 17 17,T.replicate 30 "λ界"),
           (Selection 31 8,"selected λ界\ttext"),(Selection 25 25,T.replicate 5000 "界"),
           (Selection 4096 4096,"full end")] $ \(sel,addition)->
      checkEdit nonuniform sel addition (pasted addition (question nonuniform sel))
    let large=(newBuffer (T.replicate 4096 "界")) {saved=error "question selection forced baseline",undoStack=error "question selection forced Undo"}
        focused=chat {chatQuestion=Just (ChatQuestion 1 "Answer?" [] Nothing large (Selection 0 0) True)}
    _<-evaluate (prepareBuffer large)
    _<-evaluate (questionActive focused)
    beforeAllocation<-getAllocationCounter
    selected<-evaluate (maybe (-1) (caret.questionSelection) (chatQuestion (fst (runCommand SelectAll focused))))
    afterAllocation<-getAllocationCounter
    check "inline selection does not normalize the existing answer" (selected==4096 && withinBudget profile (beforeAllocation-afterAllocation) (8000))
    let first=pasted inserted initial
        second=pasted "more" first
    check "successive inline edits retain earlier Undo" (textOf (fst (runCommand Undo second))==textOf first && textOf (fst (runCommand Undo (fst (runCommand Undo second))))==before)
    putStrLn "inline question insertion checks passed"

-- Acceptance consumes only the submitted immutable draft, including hidden views.
-- Gates use the same ACP process and held-read fixture as the other owner checks.
draftReceiptChecks :: IO ()
#ifdef mingw32_HOST_OS
draftReceiptChecks=pure ()
#else
draftReceiptChecks=withTextPresentation $ \presentation->
  let tickConversation=tickPresented presentation
  in bracket temporary removePathForcibly $ \root->
  bracket (lookupEnv "XDG_CONFIG_HOME" <* setEnv "XDG_CONFIG_HOME" (root </> "config")) (restoreDraftEnvironment "XDG_CONFIG_HOME") $ \_->
  bracket (lookupEnv "XDG_DATA_HOME" <* setEnv "XDG_DATA_HOME" (root </> "data")) (restoreDraftEnvironment "XDG_DATA_HOME") $ \_->
  bracket (lookupEnv "THC_EDIT_SESSION" <* unsetEnv "THC_EDIT_SESSION") (restoreDraftEnvironment "THC_EDIT_SESSION") $ \_->do
    let server=root </> "provider.py"
        context=root </> "thc.toml"
        gate=root </> "steer-gate"
        source=root </> "Source.hs"
        environment=object ["THC_LOG" .= (root </> "messages.jsonl"),"THC_SOURCE" .= source,"THC_SECOND" .= source,"THC_RESUME" .= ("yes"::T.Text)]
        send runtime "configure" (_:command:args:env:_) desktop=humanMenuAction runtime AgentOptions (Just [command,args,env]) desktop
        send runtime action values desktop=snd <$> conversationEffects runtime (\d _->pure (False,d)) desktop [AgentAction action values]
        configure runtime d=send runtime "configure" ["0","python3",json [server],json environment] d >>= send runtime "show" []
        prompt runtime text=send runtime "send" ["0",text,"false","false","false"]
        promptStarted runtime text desktop=do
          before<-length <$> readMessages (root </> "messages.jsonl")
          submitted<-prompt runtime text desktop
          let received entry=case (field "method" entry::Maybe T.Text,field "params" entry::Maybe Value) of
                (Just "session/prompt",Just params)->case (field "prompt" params::Maybe [Value]) of
                  Just (first:_)->field "text" first==Just text
                  _->False
                _->False
          await runtime "provider prompt receipt"
            (const (any received . drop before <$> readMessages (root </> "messages.jsonl"))) submitted
        await runtime label predicate desktop=do
          observed<-newIORef (status desktop,agentReplying desktop,agentQueued desktop)
          let loop d=do
                next<-tickConversation runtime d
                writeIORef observed (status next,agentReplying next,agentQueued next)
                accepted<-predicate next
                if accepted then pure next else threadDelay 10000 >> loop next
          result<-timeout 8000000 (loop desktop)
          case result of
            Just accepted->pure accepted
            Nothing->do
              lastState<-readIORef observed
              messages<-readMessages (root </> "messages.jsonl")
              error ("Draft receipt timeout: "++label++"; state="++show lastState++"; provider="++show (map (field "method" :: Value -> Maybe T.Text) (drop (max 0 (length messages-6)) messages)))
        primaryDone runtime label=await runtime (label++" primary acceptance") $ \d->do
          reply<-agentSettingsReply runtime d
          value<-reply >>= either (error.T.unpack) pure
          pure (field "replying" value==Just False)
        fresh original=do
          replacement<-evaluate (newBuffer (T.copy (contents original)))
          old<-captureVersion original; new<-captureVersion replacement
          check "draft fixture replaces equal text at equal revision" (old/=new && revision original==revision replacement)
          pure replacement
    BS.writeFile server (TE.encodeUtf8 (T.pack providerScript))
    BS.writeFile source "main=1\n"
    let base=(addDocument (Just (FileState source Nothing)) (newBuffer "main=1\n") (initialDesktop (100,35))) {sideTree=Just (emptySidebar root 20 False)}
    -- Submission identity is captured before the initial provider handshake.
    bracket (lookupEnv "THC_CONNECT_GATE" <* setEnv "THC_CONNECT_GATE" gate) (restoreDraftEnvironment "THC_CONNECT_GATE") $ \_->
      forM_ [False,True] $ \cancelled->do
        before<-length <$> readMessages (root </> "messages.jsonl")
        createNamedPipe gate 0o600
        withHeldRead server gate "connected" $ \opened release writer->do
          C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \runtime->do
           configured<-configure runtime base
           original<-evaluate (newBuffer "stream")
           submitted<-submit runtime QuerySubmit (draftBuffer original configured)
           let awaitConnection d=do
                 openedNow<-not <$> isEmptyMVar opened
                 if openedNow then pure d else tickConversation runtime d >>= \next->threadDelay 1000 >> awaitConnection next
           connecting<-timeout 3000000 (awaitConnection submitted) >>= maybe (error "Initial editor connection did not reach its gate") pure
           waitForReader opened
           followup<-evaluate (newBuffer "stream\nconnecting followup")
           queuedConnecting<-submit runtime QuerySubmit (draftBuffer followup connecting)
           check "input while initializing joins the original provider queue" (agentQueued queuedConnecting==1)
           retired<-if cancelled then send runtime "cancel" [] queuedConnecting >>= tickConversation runtime else pure queuedConnecting
           newer<-fresh original
           unless cancelled (putMVar release WriteHeldPayload >> wait writer)
           when cancelled $ check "Cancel removes captured startup queries before completing the handshake" (agentQueued retired==0)
           let sentTexts :: [Value] -> [Maybe T.Text]
               sentTexts messages=
                 [case (field "prompt" params::Maybe [Value]) of Just (first:_)->field "text" first; _->Nothing
                 | entry<-messages,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
           -- Observe this request at its provider, not a momentarily idle view.
           delivered<-if cancelled then pure (draftBuffer newer retired) else
             await runtime "initial queued prompt receipt"
               (\_->elem (Just ("stream\nconnecting followup"::T.Text)) . sentTexts . drop before <$> readMessages (root </> "messages.jsonl"))
               (draftBuffer newer retired)
           accepted<-primaryDone runtime "connecting replacement" delivered
           sent<-sentTexts . drop before <$> readMessages (root </> "messages.jsonl")
           unless cancelled $ check ("initial connection accepts queued input in order: "++show (sent,status accepted,agentReplying accepted,agentQueued accepted)) (sent==[Just "stream",Just "stream\nconnecting followup"])
           check "connecting submission cannot clear a same-text new draft" (contents (composerBuffer accepted)=="stream")
          when cancelled $ do
           -- Conversation teardown joins acquisition retirement before the gate
           -- closes. Do not race a fixture write against the cancelled reader.
           putMVar release AbandonHeldPayload
           wait writer
           methods<-map (field "method" :: Value -> Maybe T.Text) . drop before <$> readMessages (root </> "messages.jsonl")
           check "cancellation retires the held startup without starting a session or sending a prompt"
             (methods==[Just "initialize"])
        removeFile gate
    writeFile context "[editor.agent]\ncontext='receipt guidance'\n"
    forM_ [(False,False,False),(False,True,False),(False,True,True),(True,False,False),(True,True,False)] $ \(steer,replaced,requeue)->withObservedInput ConversationInput.primaryInput $ \acknowledged declaration->C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just declaration) (Just ConversationInput.childInput) consoles root $ \runtime->do
      let scenario=if steer then (if replaced then "steer replacement" else "steer unchanged") else if requeue then "query requeue" else if replaced then "query replacement" else "query unchanged"
      configured<-configure runtime base
      connected<-prompt runtime "stream" configured >>= primaryDone runtime (scenario++" connect")
      untouched<-evaluate (newBuffer "stream")
      independent<-prompt runtime "stream" (draftBuffer untouched connected) >>= primaryDone runtime (scenario++" independent")
      check "independent prompt does not consume the composer" (contents (composerBuffer independent)=="stream")
      active<-if steer then do
        -- Wire arrival can precede host adoption of the ProviderTurn. Consume
        -- this Query's exact draft before testing Steer against its active turn.
        waiting<-evaluate (newBuffer "wait")
        waitingReceipt<-captureVersion waiting
        submittedWait<-submit runtime QuerySubmit (draftAt waiting (Selection 4 4) independent)
        admitted<-await runtime "wait input send admission" (\d->do
          unchanged<-versionCurrent waitingReceipt (composerBuffer d)
          pure (not unchanged && bufferLength (composerBuffer d)==0)) submittedWait
        -- This callback belongs to the accepted Query; the next one must still
        -- identify the Steer whose retained service is checked below.
        _<-timeout 3000000 (takeMVar acknowledged) >>= maybe (error "Wait input command did not acknowledge") pure
        pure admitted
        else pure independent
      original<-evaluate (newBuffer (if steer then "direction" else "stream"))
      -- Preparation may finish off-thread, but only a later serialized tick adopts it.
      beforeSubmission<-readMessages (root </> "messages.jsonl")
      submittedReceipt<-captureVersion original
      submitted<-submit runtime (if steer then SteerSubmit else QuerySubmit) (draftBuffer original active)
      sameDraft<-versionCurrent submittedReceipt (composerBuffer submitted)
      check "submitted draft remains pending before owner adoption" (agentReplying submitted && sameDraft)
      current<-if replaced then fresh original else pure original
      staged<-if requeue then do
        queuedIntent<-submit runtime QuerySubmit (draftBuffer current submitted)
        pendingCurrent<-captureVersion current >>= \version->versionCurrent version (composerBuffer queuedIntent)
        check "same-text replacement is a new queued query before adoption" (agentQueued queuedIntent==1 && pendingCurrent)
        queued<-await runtime "replacement queued acceptance" (pure . (==0) . bufferLength . composerBuffer) queuedIntent
        newest<-fresh original
        pure (draftBuffer newest queued)
        else if not steer && not replaced then do
          duplicate<-submit runtime QuerySubmit submitted
          samePending<-versionCurrent submittedReceipt (composerBuffer duplicate)
          check "unchanged pending draft is submitted once" (agentQueued duplicate==0 && samePending)
          pure duplicate
        else pure (draftBuffer current submitted)
      let sourceFrame=fromMaybe (error "Missing receipt source frame") (listToMaybe [w | w<-windows staged,Just doc<-[windowDocument (buffers staged) w],fmap filePath (documentFile doc)==Just source])
          hidden=if steer then focusWindow (windowId sourceFrame) staged else staged
      settled<-primaryDone runtime scenario hidden
      let restored=if steer then selectConversationView "" "Primary" settled else settled
      services<-timeout 3000000 (takeMVar acknowledged) >>= maybe (error "Primary input command did not acknowledge") pure
      expired<-timeout 1000000 (submitPrimaryInput services "retained command must not send")
      check "primary input service rejects after its acknowledged command completes"
        (case expired of Just (Left _)->True; _->False)
      when requeue $ do
        afterSubmission<-readMessages (root </> "messages.jsonl")
        let prompts values=[params | entry<-values,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
            added=drop (length (prompts beforeSubmission)) (prompts afterSubmission)
            firstText params=case (field "prompt" params::Maybe [Value]) of Just (first:_)->field "text" first; _->Nothing
        check "replacement query reaches the provider once in submission order" (length added==2 && all ((==Just ("stream"::T.Text)).firstText) added)
      check "acceptance preserves a replacement draft and clears only the submitted one"
        (if replaced then contents (composerBuffer restored)==contents original else bufferLength (composerBuffer restored)==0)
    bracket (lookupEnv "THC_CANCEL_GATE" <* setEnv "THC_CANCEL_GATE" gate) (restoreDraftEnvironment "THC_CANCEL_GATE") $ \_->
      C.withConsoles $ \consoles->withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \runtime->do
        configured<-configure runtime base
        received<-promptStarted runtime "wait" configured
        let agents=conversationAgents runtime
        active<-await runtime "steering turn advertised"
          (const (maybe False (const True) <$> AH.agentSteeringTurn (AR.agentHub agents) (AR.primaryAgent agents))) received
        turn<-AH.agentSteeringTurn (AR.agentHub agents) (AR.primaryAgent agents)
          >>= maybe (error "Primary steering turn is missing") pure
        before<-readMessages (root </> "messages.jsonl")
        createNamedPipe gate 0o600
        withHeldRead server gate "cancelled" $ \opened release writer->do
          cancelling<-send runtime "cancel" [] active >>= await runtime "cancellation reached provider" (const (not <$> isEmptyMVar opened))
          refused<-submit runtime SteerSubmit (draftBuffer (newBuffer "after cancel") cancelling)
          (receipt,_)<-AH.agentConfiguration (AR.agentHub agents) (AR.primaryAgent agents) >>= either (error.T.unpack) pure
          withAsync (AH.steerAgentAt (AR.agentHub agents) receipt turn "late direct steering") $ \request->do
            pending<-await runtime "cancelled turn refuses direct control" (const (maybe False (const True) <$> poll request)) refused
            outcome<-wait request
            check "fresh direct steering cannot enter a cancelling primary turn" (either (const True) (const False) outcome)
            putMVar release WriteHeldPayload; wait writer
            settled<-primaryDone runtime "cancellation acknowledgement" pending
            check "steering during primary cancellation retains the draft" (contents (composerBuffer settled)=="after cancel")
          after<-readMessages (root </> "messages.jsonl")
          check "cancelling primary sends no later steering to the provider"
            (not (any ((==Just ("_session/steering"::T.Text)).field "method") (drop (length before) after)))
        removeFile gate
    bracket (lookupEnv "THC_EDIT_SESSION" <* setEnv "THC_EDIT_SESSION" (replicate 48 'c')) (restoreDraftEnvironment "THC_EDIT_SESSION") $ \_->
      bracket (lookupEnv "THC_STEER_GATE" <* setEnv "THC_STEER_GATE" gate) (restoreDraftEnvironment "THC_STEER_GATE") $ \_->
        forM_ [False,True] $ \replaced->withObservedInput ConversationInput.childInput $ \acknowledged declaration->C.withConsoles $ \consoles -> withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just declaration) consoles root $ \runtime->do
          _<-configure runtime base
          let hub=AR.agentHub (conversationAgents runtime)
          ident<-AH.spawnAgent hub AH.Human (AH.SpawnSpec "Receipt child" "wait" root AH.Shared AH.Fresh Nothing Nothing) >>= either (error.T.unpack) pure
          _<-AH.sendAgent hub AH.Human ident "wait" >>= either (error.T.unpack) pure
          let running=do value<-AH.statusAgent hub AH.Human ident >>= either (error.T.unpack) pure
                         if field "status" value==Just ("running"::T.Text) then pure () else threadDelay 10000 >> running
          timeout 3000000 running >>= maybe (error "Receipt child did not start") pure
          original<-evaluate (newBuffer "child direction")
          let target=AH.agentIdText ident
          childView<-openChild runtime ident base
          let selected=draftBuffer original childView
          createNamedPipe gate 0o600
          withHeldRead server gate "accepted" $ \opened release writer->do
            submitted<-submit runtime SteerSubmit selected
            waitForReader opened
            current<-if replaced then fresh original else pure original
            hidden<-send runtime "show" [] (draftBuffer current submitted)
            putMVar release WriteHeldPayload; wait writer
            let accepted _=do
                  value<-AH.statusAgent hub AH.Human ident >>= either (error.T.unpack) pure
                  pure (field "status" value==Just ("idle"::T.Text))
            settled<-await runtime "child acceptance" accepted hidden
            restored<-await runtime "child control completion" (pure . not . agentReplying) (selectConversationView target "Receipt child" settled)
            check "child acceptance preserves a replacement draft and clears only its submitted draft"
              (if replaced then contents (composerBuffer restored)==contents original else bufferLength (composerBuffer restored)==0)
            services<-timeout 3000000 (takeMVar acknowledged) >>= maybe (error "Child input command did not acknowledge") pure
            expired<-timeout 1000000 (submitInput services "retained command must not send")
            check "child input service rejects after its acknowledged command completes"
              (case expired of Just (Left _)->True; _->False)
            when replaced $ do
              restarted<-sessionMenuAction runtime AgentNew Nothing restored
              let childAgain=selectConversationView target "Receipt child" restarted
              retained<-sameDraftRoot restored childAgain
              check "New conversation selects the real primary editor and retains the child draft"
                (T.null (conversationTarget restarted) && activeConversation restarted && activeEditorMount restarted/=Nothing &&
                 retained && composerSelection childAgain==composerSelection restored)
          removeFile gate
    putStrLn "draft receipt checks passed"
  where
    restoreDraftEnvironment name=maybe (unsetEnv name) (setEnv name)
    withObservedInput declaration action=do
      acknowledged<-newEmptyMVar
      action acknowledged (observeInput acknowledged declaration)
    -- Keep the real plugin validation, service call and reply adapter. Draft
    -- adoption above proves the observed command has returned to its owner.
    observeInput acknowledged (InputDeclaration spec limit definition arguments result)=
      InputDeclaration spec limit (definition {Command.commandRun= \services input->do
        reply<-Command.commandRun definition services input
        case reply of Right _->tryPutMVar acknowledged services >> pure (); Left _->pure ()
        pure reply}) arguments result
#endif

-- Each reply cell and first-poll observation belongs to its exact turn.
-- Content can arrive before admission or during the terminal receipt poll.
completionOrderChecks :: IO ()
completionOrderChecks=withTextPresentation $ \presentation->
  bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $
  scoped "THC_EDIT_SESSION" Nothing $ do
    delivered<-STM.newTQueueIO
    replies<-STM.newTVarIO []
    stopped<-newEmptyMVar
    let caps=AH.Capabilities False False False []
        stop=STM.atomically $ STM.readTVar replies >>= mapM_ (\cell->void (STM.tryPutTMVar cell (Left "Provider stopped.")))
        acquire _ _ _ _ _ host _ emit=pure $ Right AH.AgentDriver
          { AH.driverDirectory=root,AH.driverSessionKey="completion-order",AH.driverCapabilities=caps
          , AH.driverConfigure=const (pure (Right caps)),AH.driverCancel=stop
          , AH.driverStop=stop >> void (tryPutMVar stopped ())
          , AH.driverSteer= \_ _ _ _->pure (Left "No steering in this provider.")
          , AH.driverDeliver= \turn query _ submission->do
              admitted<-STM.atomically (Provider.claimProviderSubmission submission)
              unless admitted (error "Completion submission was already retired")
              cell<-STM.newEmptyTMVarIO
              firstPoll<-STM.newTVarIO (Nothing,False)
              STM.atomically (STM.modifyTVar' replies (cell:))
              let publish ident text=case ProviderAgent.providerContent host of
                    Just content->content (Just ident) (ProviderAgent.ProviderMessage "Agent" text)
                    Nothing->error "Primary content callback is missing"
                  finish=STM.atomically (void (STM.tryPutTMVar cell (Right (Provider.ProviderTurnResult "" False (Just "end_turn")))))
                  pollReply=do
                    (result,newlySucceeded)<-STM.atomically $ do
                      result<-STM.tryReadTMVar cell
                      (seen,alreadySucceeded)<-STM.readTVar firstPoll
                      let first=case seen of Nothing->Just (case result of Just _->True; Nothing->False); Just _->seen
                          succeeded=case result of Just (Right _)->True; _->False
                      STM.writeTVar firstPoll (first,alreadySucceeded || succeeded)
                      pure (result,succeeded && not alreadySucceeded)
                    when (newlySucceeded && AH.messageText query=="late") (publish turn "Final late text")
                    when (newlySucceeded && AH.messageText query=="disconnect") (emit AH.ProviderClosed)
                    pure result
                  retire=STM.atomically (void (STM.tryPutTMVar cell (Left "Turn retired.")))
                  cancelTurn=unless ("ignored cancel" `T.isSuffixOf` AH.messageText query) $
                    STM.atomically (void (STM.tryPutTMVar cell (Right (Provider.ProviderTurnCancelled "cancelled"))))
                  receipt=Provider.ProviderTurn turn (Provider.ProviderReply pollReply (STM.atomically (STM.readTMVar cell)) retire) cancelTurn
              when (AH.messageText query=="early") (publish turn "Final early text" >> finish)
              STM.atomically (STM.writeTQueue delivered (turn,publish,finish,firstPoll))
              pure (Right receipt) }
        send runtime text d=snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) d
          [AgentAction "send" ["0",text,"false","false","false"]]
        await runtime label predicate desktop=timeout 8000000 (loop desktop) >>= maybe (error ("Completion order: "++label)) pure
          where loop d=do
                  next<-tickPresented presentation runtime d
                  ready<-predicate next
                  if ready then pure next else threadDelay 1000 >> loop next
        completed runtime observation d=do
          (_,succeeded)<-STM.readTVarIO observation
          (succeeded &&) <$> idle runtime d
        idle runtime d=do
          value<-agentSettingsReply runtime d >>= id >>= either (error . T.unpack) pure
          active<-AR.primaryDeliveryActive (conversationAgents runtime)
          pure (field "replying" value==Just False && agentQueued d==0 && not active)
    C.withConsoles $ \consoles->withConversationAt (Just acquire) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
      shown<-snd <$> conversationEffects runtime (\desktop _->pure (False,desktop))
        (initialDesktop (80,25)) [AgentAction "show" []]
      started<-send runtime "early" shown
      received<-await runtime "early send admission" (const (not <$> STM.atomically (STM.isEmptyTQueue delivered))) started
      (early,_,_,earlyPoll)<-STM.atomically (STM.readTQueue delivered)
      polled<-await runtime "early exact receipt polled" (const ((/=Nothing) . fst <$> STM.readTVarIO earlyPoll)) received
      check "completed before admission is ready on its first owner poll" . (==(Just True,True)) =<< STM.readTVarIO earlyPoll
      settled<-await runtime "early completion and content adopted"
        (\d->((&& "Final early text" `T.isInfixOf` conversationText d) <$> completed runtime earlyPoll d)) polled
      next<-send runtime "late" settled
      admitted<-await runtime "late send admission" (const (not <$> STM.atomically (STM.isEmptyTQueue delivered))) next
      (late,publish,finish,latePoll)<-STM.atomically (STM.readTQueue delivered)
      pending<-await runtime "late exact receipt polled" (const ((/=Nothing) . fst <$> STM.readTVarIO latePoll)) admitted
      check "second turn has a fresh receipt and first polls pending" . (&&early/=late) . (==(Just False,False)) =<< STM.readTVarIO latePoll
      check "pending exact receipt keeps the owner busy" . not =<< idle runtime pending
      publish early "Stale old text"
      finish
      settledLate<-await runtime "late completion drains its last content"
        (\d->((&& "Final late text" `T.isInfixOf` conversationText d) <$> completed runtime latePoll d)) pending
      check "the stream from the previous turn stays out of the completed transcript"
        (not ("Stale old text" `T.isInfixOf` conversationText settledLate))
      let agents=conversationAgents runtime
          hub=AR.agentHub agents
          primary=AR.primaryAgent agents
          right=either (error . T.unpack) pure
          waitTicket ticket delay=AH.waitAgent hub AH.Human primary ticket delay >>= right
          startTicket text d=do
            ticket<-AH.sendAgent hub AH.Human primary text >>= right
            startedTicket<-await runtime "Hub send admission" (const (not <$> STM.atomically (STM.isEmptyTQueue delivered))) d
            (_,_,finishTicket,observation)<-STM.atomically (STM.readTQueue delivered)
            polledTicket<-await runtime "Hub turn owned by Primary"
              (const ((==Just False) . fst <$> STM.readTVarIO observation)) startedTicket
            pure (ticket,finishTicket,polledTicket)
      afterCancellations<-foldM (\d (viaHub,lateCancel)->do
        (ticket,finishTicket,active)<-startTicket "test cancellation" d
        when lateCancel finishTicket
        cancellation<-if viaHub
          then do
            AH.cancelAgent hub AH.Human primary >>= right
            unresolved<-waitTicket ticket 0
            check "requesting cancellation does not preempt the provider's terminal result"
              (field "status" unresolved==Just ("running"::T.Text))
            pure active
          else snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) active [AgentAction "cancel" []]
        settledCancel<-await runtime "Primary cancellation settled" (idle runtime) cancellation
        outcome<-waitTicket ticket 1000
        check "a late cancellation preserves success and an acknowledged cancel reports cancellation"
          (field "status" outcome==Just (if lateCancel then "completed" else "cancelled"::T.Text) &&
           status settledCancel==(if lateCancel then "Agent: end_turn" else "Agent: cancelled"))
        pure settledCancel) settledLate [(False,False),(False,True),(True,False),(True,True)]
      (ignoredTicket,_,ignoring)<-startTicket "ignored cancel" afterCancellations
      AH.cancelAgent hub AH.Human primary >>= right
      timedOut<-await runtime "unacknowledged cancellation retires the provider"
        (pure . (=="Agent did not acknowledge cancellation.") . status) ignoring
      timedOutTicket<-waitTicket ignoredTicket 1000
      check "an ignored cancellation settles its Hub ticket with a failure"
        (field "status" timedOutTicket==Just ("failed"::T.Text) &&
         field "error" timedOutTicket==Just ("Agent did not acknowledge cancellation."::T.Text))
      _<-timeout 3000000 (takeMVar stopped) >>= maybe (error "Timed out provider was not stopped") pure
      disconnecting<-send runtime "disconnect" timedOut
      disconnectAdmitted<-await runtime "disconnect send admission"
        (const (not <$> STM.atomically (STM.isEmptyTQueue delivered))) disconnecting
      (_,_,finishDisconnect,disconnectPoll)<-STM.atomically (STM.readTQueue delivered)
      finishDisconnect
      disconnected<-await runtime "disconnect retires the sampled completion"
        (completed runtime disconnectPoll) disconnectAdmitted
      state<-agentSettingsReply runtime disconnected >>= id >>= either (error . T.unpack) pure
      check "a sampled completion cannot overwrite the disconnect from the same drain"
        (field "connected" state==Just False && status disconnected=="Agent disconnected.")
  where
    scoped name value action=bracket (lookupEnv name <* put value) put (const action)
      where put=maybe (unsetEnv name) (setEnv name)

resumePreservationChecks :: IO ()
resumePreservationChecks=withTextPresentation $ \presentation->
  bracket temporary removePathForcibly $ \root->
  scoped "XDG_CONFIG_HOME" (Just (root </> "config")) $
  scoped "XDG_DATA_HOME" (Just (root </> "data")) $
  scoped "THC_EDIT_SESSION" Nothing $ do
    entered<-newEmptyMVar
    freshStarts<-newIORef (0::Int)
    let caps=AH.Capabilities False True False []
        model current=AH.ConfigChoice "model-id" "model" current [(current,current)]
        metadata emit name used=do
          emit (ProviderAgent.ProviderCapabilities caps {AH.configChoices=[model name]})
          emit (ProviderAgent.ProviderUsage used 100)
        hasMetadata name used d=map settingCurrent (agentSettings d)==[name] && agentContextUsage d==Just (used,100)
        noMetadata d=null (agentSettings d) && agentContextUsage d==Nothing
        gate late=do
          release<-newEmptyMVar
          putMVar entered (late,putMVar release ())
          takeMVar release
        recordedReply="Historical response\n\n[untrusted](https://example.invalid)\r\r```sh\rprintf unsafe\r```"
        toolUpdate call=ProviderAgent.ProviderTool (object ["toolCallId" .= (call::T.Text)])
        acquire _ _ _ _ _ host request emit=do
          let startId=AH.startResume request
              driver=AH.AgentDriver root (fromMaybe "original" startId) caps (const (pure (Right caps)))
                (\turn _ _ submission->do
                  admitted<-STM.atomically (Provider.claimProviderSubmission submission)
                  unless admitted (error "Resume fixture submission expired")
                  completedTurn turn $ do
                    content<-maybe (error "Resume fixture is missing its content callback") pure (ProviderAgent.providerContent host)
                    content (Just turn) (ProviderAgent.ProviderMessage "Agent" "Original transcript text")
                    pure (Right emptyTurnResult)) (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering"))
          case startId of
            Nothing->do
              attempt<-atomicModifyIORef' freshStarts (\count->(count+1,count))
              if attempt==0 then pure (Right driver) else do
                content<-maybe (error "New fixture is missing its content callback") pure (ProviderAgent.providerContent host)
                when (attempt<4) (content Nothing (toolUpdate "candidate-new"))
                metadata emit "early-new" 5
                metadata emit "latest-new" 40
                gate (pure ())
                case attempt of
                  1->emit ProviderAgent.ProviderClosed >> pure (Left "Fixture refused New.")
                  3->emit ProviderAgent.ProviderClosed >> pure (Right driver)
                  _->pure (Right driver)
            Just sid->do
              content<-maybe (error "Resume fixture is missing its content callback") pure (ProviderAgent.providerContent host)
              history<-maybe (error "Resume fixture has no replay callback") pure (ProviderAgent.providerReplay host)
              content Nothing (toolUpdate ("load-tool-"<>sid))
              content Nothing (ProviderAgent.ProviderPlan (object ["resume" .= sid]))
              history (ProviderAgent.ProviderReplay
                [ProviderAgent.ReplayedUser ("Historical question with "<>sid),
                 ProviderAgent.ReplayedAssistant (T.replicate (ProviderAgent.providerReplayEntryByteLimit+1) "?"),
                 ProviderAgent.ReplayedAssistant recordedReply] False)
              metadata emit "early-resume" 5
              metadata emit ("latest-"<>sid) 30
              gate (do
                content Nothing (toolUpdate "late-retired-tool")
                when (sid=="failure") (metadata emit "retired" 99)
                history (ProviderAgent.ProviderReplay [ProviderAgent.ReplayedAssistant "Stale replay"] False))
              case sid of
                "failure"->pure (Left "Provider refused this session.")
                "closed"->emit ProviderAgent.ProviderClosed >> pure (Right driver)
                _->pure (Right driver)
        action runtime name args d=snd <$> conversationEffects runtime (\desktop _->pure (False,desktop)) d [AgentAction name args]
        await runtime label accept desktop=timeout 8000000 (loop desktop) >>= maybe (error ("Resume preservation: "++label)) pure
          where loop d=do
                  next<-tickPresented presentation runtime d
                  if accept next then pure next else threadDelay 1000 >> loop next
        oldText="Original transcript text"
        hasOld=T.isInfixOf oldText . conversationText
        primarySource d=conversationSource =<< M.lookup "" (conversationViews d)
        failed d=maybe False ((=="Cannot start agent") . dialogTitle) (dialog d)
        checkpointItems path d=do
          writeCheckpoint path d >>= either (error . T.unpack) pure
          recorded<-decodeStrict' <$> BS.readFile path
          let items=do
                views<-recorded >>= field "conversationViews" :: Maybe [Value]
                primary<-find ((==Just (""::T.Text)) . field "target") views
                field "body" primary >>= field "items" :: Maybe [Value]
          maybe (error "Missing primary checkpoint items") pure items
        labels items=[label | item<-items,Just label<-[field "content" item >>= field "label" :: Maybe T.Text]]
        messages items=[text | item<-items,Just text<-[field "content" item >>= field "markdown" :: Maybe T.Text]]
    C.withConsoles $ \consoles->
      withConversationAt (Just acquire) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) Nothing consoles root $ \runtime->do
        shown<-action runtime "show" [] (initialDesktop (100,40))
        sent<-action runtime "send" ["0","initial","false","false","false"] shown
        completed<-await runtime "initial transcript completed" (\d->not (agentReplying d) && hasOld d) sent
        let drafted=draftAt (newBuffer "keep this unsent draft") (Selection 5 9) completed
            originalSource=primarySource completed
            awaitPending sid d=do
              loading<-sessionMenuAction runtime AgentResume (Just sid) d
              (late,release)<-timeout 3000000 (takeMVar entered) >>= maybe (error "Resume candidate did not enter gated startup") pure
              pending<-tickPresented presentation runtime loading
              check "pending resume retains the previous transcript and source"
                (agentReplying pending && hasOld pending && originalSource/=Nothing && primarySource pending==originalSource)
              check "starting Resume keeps its candidate metadata private" (noMetadata pending)
              pure (pending,late,release)
            checkpoint=checkpointItems (root </> "pending-resume.checkpoint")
        originalItems<-checkpoint drafted
        (pending,lateRetired,releaseFailure)<-awaitPending "failure" drafted
        savedMessages<-checkpoint pending
        check "a pending resume checkpoint retains the original transcript"
          (savedMessages==originalItems && any (\item->(field "content" item >>= field "markdown")==Just oldText) savedMessages)
        queued<-submit runtime QuerySubmit pending
        releaseFailure
        failure<-await runtime "provider refused resume" failed queued
        kept<-sameDraftRoot drafted failure
        check "failed resume keeps the existing transcript and queued draft"
          (hasOld failure && kept && composerSelection failure==composerSelection drafted && agentQueued failure==0 &&
            not ("Historical response" `T.isInfixOf` conversationText failure) && noMetadata failure)
        let dismissed=fst (runCommand DialogCancel failure)
        (cancelling,_,_)<-awaitPending "cancelled" dismissed
        cancelled<-action runtime "cancel" [] cancelling
        settled<-tickPresented presentation runtime cancelled
        keptCancel<-sameDraftRoot drafted settled
        check "cancelled resume keeps the existing transcript and draft"
          (hasOld settled && keptCancel && not (agentReplying settled))
        (closing,_,releaseClosed)<-awaitPending "closed" settled
        repeatedItems<-checkpoint closing
        check "repeated resume after failure and cancellation retains the same checkpoint source"
          (repeatedItems==originalItems)
        releaseClosed
        closed<-await runtime "provider closed before adoption" failed closing
        check "a provider closing before resume adoption keeps the transcript"
          (hasOld closed && "disconnected while resuming" `T.isInfixOf` status closed)
        (loading,lateSuccessful,releaseResumed)<-awaitPending "success" (fst (runCommand DialogCancel closed))
        lateRetired
        releaseResumed
        resumed<-await runtime "new transcript adopted"
          (\d->not (agentReplying d) && primarySource d/=originalSource && not (hasOld d)) loading
        keptSuccess<-sameDraftRoot drafted resumed
        check "successful resume replaces the transcript and retains the unsent draft" (not (hasOld resumed) && keptSuccess)
        check "Resume adopts the latest staged settings and usage from its own acquisition"
          (hasMetadata "latest-success" 30 resumed)
        resumeRecord<-awaitResumeRecord (root </> "config" </> "thc-edit" </> "agent-session.json") "success"
        check "successful resume persists the adopted session"
          ((resumeRecord >>= field "sessionId")==Just ("success"::T.Text))
        adoptedItems<-checkpoint resumed
        check "successful resume adopts each candidate tool and plan once without retired notifications"
          (labels adoptedItems==["load-tool-success","Plan"])
        let historyMarkdown label text=label<>"\n\n"<>T.unlines (map ("    "<>) (T.splitOn "\n" (T.replace "\r" "\n" text)))
            replayMarkdown=[historyMarkdown "User (provider history)" "Historical question with [private]",
              historyMarkdown "Agent (provider history)" recordedReply]
        check "successful Resume adopts bounded, scrubbed replay in provider order"
          (messages adoptedItems==replayMarkdown)
        lateSuccessful
        afterReplay<-await runtime "historical reply is visible"
          (\d->all (`T.isInfixOf` conversationText d)
            ["Historical question with [private]","Historical response","Some provider history was omitted."]) resumed
        check "history attribution is visible and late replay never appends a record"
          (all (`T.isInfixOf` conversationText afterReplay) ["User (provider history)","Agent (provider history)"] &&
            not ("Stale replay" `T.isInfixOf` conversationText afterReplay))
        let replayBody=conversationBodySnapshot "" afterReplay
        check "provider history has no links or shell actions"
          (case replayBody >>= W.preparedWindowSemantics of
            Just semantics->Vec.null (W.textLinks semantics) && Vec.null (W.textShellBlocks semantics)
            Nothing->False)
        check "guest-readable viewport masks provider history text"
          (case replayBody >>= sanitizedPreparedContent of
            Just (True,text)->not (any (`T.isInfixOf` contentSlice text 0 (contentLength text))
              ["Historical question","Historical response","printf unsafe"])
            _->False)
        let frame=windowId (fromMaybe (error "Missing replay window") (activeWindow afterReplay))
        reference<-either (error . T.unpack) pure (windowReadTarget afterReplay frame)
        image<-captureWindow afterReplay reference >>= either (error . T.unpack) pure
        arguments<-either (error . T.unpack) pure (WR.readArguments (Just frame) 1 100)
        page<-windowPage image arguments >>= either (error . T.unpack) pure
        check "canonical guest reads redact replay even outside the viewport"
          (let result=WR.windowPage page; text=BufferRead.pageText result in
            BufferRead.pageRedacted result && "Provider history (private)" `T.isInfixOf` text &&
              not (any (`T.isInfixOf` text) ["Historical question","Historical response","printf unsafe"]))

        prompted<-action runtime "send" ["0","First live query after Resume","false","false","false"] afterReplay
        live<-await runtime "first resumed prompt finishes after history"
          (\d->not (agentReplying d) && hasOld d) prompted
        priorItems<-checkpoint live
        check "first live prompt and answer follow replay without merging or duplication"
          (messages priorItems==replayMarkdown++["First live query after Resume",oldText])

        let copyEffectsAt desktop effects=snd <$> textPresentationEffects presentation
              (conversationEffects runtime (\d _->pure (False,d))) desktop effects
            hasCopy d=clipboard d/=clipboard live
            historyUser="User (provider history)"
            historyAgent="Agent (provider history)"
            literalReply=T.replace "\r" "\n" recordedReply
            recordIdWithRole role=case [ident | item<-priorItems, (field "content" item >>= field "role")==Just role,
                  Just ident<-[field "id" item]] of
              [ident]->BodyItemId ident
              _->error ("Missing unique copy role "++T.unpack role)
        rawTarget<-captureConversationOperation runtime live >>= either (error . T.unpack) pure
        rawPending<-copyEffectsAt live [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt rawTarget))]
        raw<-await runtime "raw replay copy completes" hasCopy rawPending
        check "raw copy uses each history role once and preserves literal markdown"
          (all (\label->T.count label (clipboard raw)==1) [historyUser,historyAgent] &&
            (historyUser<>"\nHistorical question with [private]") `T.isInfixOf` clipboard raw &&
            (historyAgent<>"\n"<>literalReply) `T.isInfixOf` clipboard raw)
        let replayRange=BodySelection (BodyPoint (recordIdWithRole historyUser) 0 0)
              (BodyPoint (recordIdWithRole "Agent") 0 (T.length oldText))
            selected=live {conversationViews=M.adjust (\view->view {conversationReplySelection=Just replayRange}) "" (conversationViews live)}
            (copying,copyRequests)=runCommand Copy selected
        check "guest restrictions still reject raw and selected conversation copy"
          (not (guestCommandAllowed AgentCopyRaw) && not (guestCommandAllowedIn selected Copy) &&
            not (null copyRequests) && not (guestEffectsAllowed copyRequests))
        pendingCopy<-copyEffectsAt copying copyRequests
        mixed<-await runtime "mixed replay selection copy completes" hasCopy pendingCopy
        check "mixed selection attributes provider history and live messages separately"
          (clipboard mixed==T.intercalate "\n\n"
            [historyUser<>": Historical question with [private]",historyAgent<>": "<>literalReply,
              "User: First live query after Resume","Bot: "<>oldText])

        let prior=primarySource live
            resumePath=root </> "config" </> "thc-edit" </> "agent-session.json"
            expectRetained label d=do
              saved<-decodeStrict' <$> BS.readFile resumePath
              items<-checkpoint d
              sameDraft<-sameDraftRoot drafted d
              check label (primarySource d==prior && (saved::Maybe Value)==resumeRecord &&
                items==priorItems && sameDraft && composerSelection d==composerSelection drafted)
            newPending d=do
              starting<-sessionMenuAction runtime AgentNew Nothing d
              (_,release)<-timeout 3000000 (takeMVar entered) >>= maybe (error "New candidate did not enter gated startup") pure
              pendingNew<-tickPresented presentation runtime starting
              check "starting New keeps its candidate metadata private" (noMetadata pendingNew)
              pure (pendingNew,release)
        (newStarting,releaseNewFailure)<-newPending live
        expectRetained "pending New keeps previous history, checkpoint and draft" newStarting
        releaseNewFailure
        newFailed<-await runtime "New acquisition failure after close" failed newStarting
        expectRetained "failed New keeps previous history, checkpoint and draft" newFailed
        check "startup error takes precedence over closing the rejected New provider"
          (status newFailed=="Fixture refused New." && noMetadata newFailed)

        (newCancelling,_)<-newPending (fst (runCommand DialogCancel newFailed))
        newCancelled<-action runtime "cancel" [] newCancelling >>= tickPresented presentation runtime
        expectRetained "cancelled New keeps previous history, checkpoint and draft" newCancelled
        check "cancelled New reports its own operation" (status newCancelled=="New conversation cancelled.")

        (closingNew,releaseNewClosed)<-newPending newCancelled
        releaseNewClosed
        closedNew<-await runtime "New provider closes before adoption" failed closingNew
        expectRetained "closed New candidate never replaces history or checkpoint" closedNew
        check "a closed driver reports New startup failure" ("opening a new session" `T.isInfixOf` status closedNew)
        check "a closed New candidate does not publish its metadata" (noMetadata closedNew)

        (successfulNew,releaseNewSuccess)<-newPending (fst (runCommand DialogCancel closedNew))
        releaseNewSuccess
        replaced<-await runtime "successful New clears the old history"
          (\d->not (agentReplying d) && primarySource d/=prior) successfulNew
        replacedItems<-checkpoint replaced
        check "successful New clears the prior transcript and keeps the private draft"
          . (null replacedItems &&) =<< sameDraftRoot drafted replaced
        check "New adopts the latest staged settings and usage from its own acquisition"
          (hasMetadata "latest-new" 40 replaced)
        freshRecord<-awaitResumeRecord resumePath "original"
        check "successful New updates the saved provider session"
          ((freshRecord >>= field "sessionId")==Just ("original"::T.Text))
  where
    scoped name value action=bracket (lookupEnv name <* put value) put (const action)
      where put=maybe (unsetEnv name) (setEnv name)

awaitResumeRecord :: FilePath -> T.Text -> IO (Maybe Value)
awaitResumeRecord path expected=timeout 5000000 loop >>= maybe (error "Resume record was not saved") pure
  where
    loop=do
      loaded<-try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      let record=either (const Nothing) decodeStrict' loaded
      if (record >>= field "sessionId")==Just expected then pure record else threadDelay 1000 >> loop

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
    attempts<-newIORef []
    let caps=AH.Capabilities False False False []
        acquire _ _ _ _ _ _ request _=pure $ case AH.startResume request of
          Just "failed"->Left "Fixture startup refused."
          requested->Right (AH.AgentDriver root (fromMaybe "first" requested) caps
            (const (pure (Right caps))) (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult)))
            (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering")))
        persistResume path launch cwd ident=do
          modifyIORef' attempts (++[ident])
          case ident of
            "first"->putMVar firstSave () >> takeMVar releaseFirst >> pure (Left "Outdated write failure.")
            "latest"->do
              putMVar newestSave path
              takeMVar releaseNewest
              persistPrivateSettings path (object ["sessionId" .= ident,"cwd" .= cwd,
                "provider" .= object ["executable" .= Provider.executable launch]])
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
            putMVar releaseFirst ()
            path<-await "latest write reached its gate" (takeMVar newestSave)
            noticed<-Conversation.tickConversation runtime rolledBack
            check "failure of an older write does not replace the current status"
              (not ("Outdated write failure" `T.isInfixOf` status noticed))
            putMVar exiting path
    withAsync run $ \worker->flip finally releaseGates $ do
      -- The final save remains gated until the scoped runtime is on its way out.
      -- Releasing it lets normal shutdown finish and makes the sidecar readable.
      path<-await "latest save is queued for shutdown" (takeMVar exiting)
      putMVar releaseNewest ()
      await "shutdown drained the latest resume record" (wait worker)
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
            (\turn message _ submission->do
              admitted<-STM.atomically (Provider.claimProviderSubmission submission)
              unless admitted (error "Queue fixture submission expired")
              let text=AH.messageText message
              modifyIORef' deliveries (++[(executable,text)])
              if text=="first ordered query" then pure (Right (Provider.ProviderTurn turn
                (Provider.ProviderReply (tryReadMVar finishFirst) (takeMVar finishFirst) (pure ())) (pure ())))
              else completedTurn turn (pure (Right emptyTurnResult)))
            (pure ()) (pure ()) (\_ _ _ _->pure (Left "No steering"))))
        await runtime label predicate desktop=timeout 5000000 (loop desktop) >>= maybe (error label) pure
          where loop d=do
                  next<-Conversation.tickConversation runtime d
                  ready<-predicate next
                  if ready then pure next else threadDelay 1000 >> loop next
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
          "Alternate" .= launchValue "changed-elsewhere"]]))
      refreshed<-reload replaced
      changedLaunch<-captureConversationOperation runtime refreshed >>= either (error . T.unpack) pure
      check "reload keeps the live launch without treating it as the externally edited saved launch"
        (Provider.executable (Session.operationProvider changedLaunch)=="alternate-fixture" &&
          Session.operationCurrentProviderName changedLaunch==Nothing)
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
        (Session.operationProviderName afterSave==Just "Saved" && Session.operationProvider afterSave==savedLaunch &&
          Session.operationProviderNames afterSave==["Alternate","Default","Saved"] && draftKept && agentQueued disconnectedSave==0)
      check "profile adoption after disconnect does not start a provider" .
        (==["default-fixture","alternate-fixture","alternate-fixture"]) =<< readIORef launches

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

agentDirectoryChecks :: IO ()
agentDirectoryChecks=bracket temporary removePathForcibly $ \root->
  bracket (lookupEnv "XDG_CONFIG_HOME" <* setEnv "XDG_CONFIG_HOME" root)
    (maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME")) $ \_->
  bracket (lookupEnv "THC_EDIT_SESSION" <* unsetEnv "THC_EDIT_SESSION")
    (maybe (unsetEnv "THC_EDIT_SESSION") (setEnv "THC_EDIT_SESSION")) $ \_->
  C.withConsoles $ \consoles->
  withConversationAt Nothing (Just AgentTranscript.presentConversation)
    (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \runtime->do
    let agents=conversationAgents runtime
        hub=AR.agentHub agents
        caps=AH.Capabilities False False False []
        driver=AH.AgentDriver root "directory-fixture" caps (const (pure (Right caps)))
          (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult))) (pure ()) (pure ())
          (\_ _ _ _->pure (Right ()))
        apply (desktop,effects)=snd <$> conversationEffects runtime (\d _->pure (False,d)) desktop effects
        open=apply . runCommand AgentDirectory
        picker d=fromMaybe (error "Missing Agents directory dialog") (dialog d)
        selected d=case picker d of
          Dialog _ (AgentDirectoryDialog ids) [ListBox _ _ i] _ _ _->listToMaybe (drop i ids)
          _->error "Missing typed directory selection"
        invoke button d=apply (submitDialog button (picker d) d)
        awaitReconnect d=do
          next<-Conversation.tickConversation runtime d
          if status next=="Select a recovered child agent to reconnect."
            then pure next
            else threadDelay 1000 >> awaitReconnect next
    first<-AH.registerAgent hub "First" root driver >>= either (error . T.unpack) pure
    second<-AH.registerAgent hub "Second" root driver >>= either (error . T.unpack) pure
    directory<-open (initialDesktop (100,35))
    check "directory initially selects Primary" (selected directory==Just (AR.primaryAgent agents))
    let (keyboard,_) = handleEvent (V.EvKey V.KDown []) directory
        keyboardAction = handleEvent (V.EvKey V.KEnter []) keyboard
    check "keyboard submits the selected agent ID"
      (case snd keyboardAction of [AgentAction "directory-select" ["0",ident]]->ident==AH.agentIdText first; _->False)
    conversation<-apply keyboardAction
    check "directory opens the exact selected conversation" (conversationTarget conversation==AH.agentIdText first)
    reopened<-open conversation
    check "directory selects the active child when reopened" (selected reopened==Just first)

    let listRect=head (fieldRects reopened (picker reopened))
        (mouse,_) = handleEvent (V.EvMouseDown (left listRect+1) (top listRect+3) V.BLeft []) reopened
        refreshRect=buttonRects mouse (picker mouse) !! 3
        x=left refreshRect+1
        y=top refreshRect
        (pressedRefresh,_) = handleEvent (V.EvMouseDown x y V.BLeft []) mouse
        mouseAction=handleEvent (V.EvMouseUp x y (Just V.BLeft)) pressedRefresh
    check "mouse refresh submits the selected agent ID"
      (case snd mouseAction of [AgentAction "directory-select" ["3",ident]]->ident==AH.agentIdText second; _->False)
    refreshed<-apply mouseAction
    check "refresh retains the selected agent" (selected refreshed==Just second)
    workspace<-invoke 1 refreshed
    check "unavailable workspace retains the picker and selection"
      (selected workspace==Just second && "no separate editor workspace" `T.isInfixOf` status workspace)
    reconnect<-invoke 2 workspace
    check "ineligible reconnect retains the picker and selection"
      (selected reconnect==Just second && "recovered child" `T.isInfixOf` status reconnect)
    stale<-apply (conversation,[AgentAction "directory-select" ["0","agent-9999"]])
    check "stale action leaves the active view intact and reports the missing agent"
      (conversationTarget stale==AH.agentIdText first && selected stale==Just first &&
        "no longer listed" `T.isInfixOf` status stale)

    let openRect=head (buttonRects reconnect (picker reconnect))
        openX=left openRect+1
        openY=top openRect
        (pressedOpen,_) = handleEvent (V.EvMouseDown openX openY V.BLeft []) reconnect
    _<-AR.requestAgentReconnect agents first >>= either (error . T.unpack) pure
    updated<-timeout 5000000 (awaitReconnect pressedOpen) >>= maybe (error "Missing async reconnect outcome") pure
    check "reconnect refresh preserves the agent currently selected"
      (selected updated==Just second)
    let (_,staleRelease)=handleEvent (V.EvMouseUp openX openY (Just V.BLeft)) updated
    check "reconnect refresh invalidates a mouse press from the previous dialog" (null staleRelease)

    let (draft,_)=handleEvent (V.EvPaste "Keep this child draft") conversation
    check "an idle child advertises Query" (submitChatAvailable QuerySubmit draft)
    _<-AH.endAgent hub AH.Human first >>= either (error . T.unpack) pure
    let staleQuery=handleEvent (V.EvKey V.KEnter []) draft
    check "the stale live view still emits a submission for host validation"
      (case snd staleQuery of [SubmitEditor _ Editor.DefaultEditor _]->True; _->False)
    refused<-apply staleQuery
    check "host validation keeps the draft when the child ends before submission"
      (contents (composerBuffer refused)=="Keep this child draft" && status refused=="Agent has ended.")
    ended<-Conversation.tickConversation runtime refused
    check "ended child removes Query from the status bar"
      (not (submitChatAvailable QuerySubmit ended) && not ("Enter Query" `T.isInfixOf` snapshot ended) &&
        "Agent has ended." `T.isInfixOf` snapshot ended)
    let (blocked,blockedEffects)=handleEvent (V.EvKey V.KEnter []) ended
        (newline,newlineEffects)=handleEvent (V.EvKey V.KEnter [V.MShift]) ended
    check "ended child blocks Query and keeps multiline drafts editable"
      (null blockedEffects && contents (composerBuffer blocked)=="Keep this child draft" &&
       null newlineEffects && "\n" `T.isInfixOf` contents (composerBuffer newline))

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
            wait runtime label predicate d=timeout 5000000 (loop d) >>= maybe (error label) pure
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
          rejected<-wait runtime "oversized catalogue save is rejected" (T.isInfixOf "1 MiB" . status) pending
          after<-target runtime rejected
          check "oversized encoded save keeps the current launch and the submitted retry"
            (Session.operationCurrentProviderName after==Just "Repaired" &&
              Session.operationProviderRetry after && Session.operationProvider after==expands)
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
          refused<-wait runtime "invalid catalogue rejects Query" unavailable requested
          newRefused<-sessionMenuAction runtime AgentNew Nothing refused
          untouched<-sameDraftRoot draft newRefused
          check "Query and New preserve the draft while blocked" (untouched && unavailable newRefused)
          let hub=AR.agentHub (conversationAgents runtime)
          child<-AH.spawnAgent hub AH.Human (AH.SpawnSpec "Blocked" "Fixture task" root AH.Shared AH.Fresh Nothing Nothing)
          check "fresh child fails before provider startup with invalid settings"
            (either (T.isInfixOf "agents.json") (const False) child)
          check "invalid settings never acquire a fallback provider" . null =<< readIORef invoked

          attempted<-configure runtime (Session.SaveProvider Session.EditLaunch "Unsaved" retry) newRefused
          rejected<-wait runtime "failed save settles" unavailable attempted
          rejectedTarget<-target runtime rejected
          check "a failed save preserves entered launch settings"
            (Session.operationProviderRetry rejectedTarget && Session.operationProvider rejectedTarget==retry)
          retryReload<-configure runtime Session.ReloadProviderLaunches rejected
          remained<-wait runtime "invalid file reload settles" unavailable retryReload
          remainedTarget<-target runtime remained
          check "failed reload preserves the retry and file bytes"
            (Session.operationProviderRetry remainedTarget && Session.operationProvider remainedTarget==retry)
          check "invalid file is never overwritten" . (==malformed) =<< BS.readFile path

          BL.writeFile path saved
          loading<-configure runtime Session.ReloadProviderLaunches remained
          loaded<-wait runtime "repaired launch catalogue reloads" ((=="Agent launch settings reloaded.").status) loading
          loadedTarget<-target runtime loaded
          check "reload selects the repaired profile and retains the unsaved retry"
            (Session.operationProviderProblem loadedTarget==Nothing && Session.operationCurrentProviderName loadedTarget==Just "Repaired" &&
              Session.operationProviderRetry loadedTarget && Session.operationProvider loadedTarget==retry)
          check "reloading neither writes nor starts a provider" . null =<< readIORef invoked
          check "reload leaves the repaired file bytes intact" . (==saved) =<< BL.readFile path
          sent<-submit runtime QuerySubmit loaded
          _<-wait runtime "repaired launch connects and submits the existing draft"
            (\d->not (agentReplying d) && T.null (contents (composerBuffer d))) sent
          check "only the repaired launch receives the query" . (==[(launch,Nothing)]) =<< readIORef invoked

        BS.writeFile path malformed
        withRuntime $ \runtime->do
          shown<-apply runtime [AgentAction "show" []] initial
          resumed<-sessionMenuAction runtime AgentResume (Just "remembered-fixture") shown
          _<-wait runtime "remembered concrete Resume succeeds" ((=="Conversation ready.").status) resumed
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
        awaitRetry runtime d=timeout 5000000 (wait d) >>= maybe (error "Launch retry was not retained") pure
          where
            wait desktop=do
              next<-Conversation.tickConversation runtime desktop
              target<-captureConversationOperation runtime next
              case target of
                Right captured | Session.operationProviderRetry captured->pure (next,captured)
                _->threadDelay 1000 >> wait next
        awaitNotice runtime notice d=timeout 5000000 (wait d) >>= maybe (error ("Missing launch notice: "++T.unpack notice)) pure
          where
            wait desktop=do
              next<-Conversation.tickConversation runtime desktop
              if notice `T.isInfixOf` status next then pure next else threadDelay 1000 >> wait next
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
            awaitForm title d=timeout 5000000 (wait d) >>= maybe (error ("Missing removal form: "++T.unpack title)) pure
              where
                wait desktop=do
                  next<-tick desktop
                  if (dialogTitle <$> dialog next)==Just title then pure next else threadDelay 1000 >> wait next
            choose label desktop=case dialog desktop of
              Just dg | [ListBox prompt options _]<-fields dg,
                        index:_<-[n | (n,value)<-zip [0..] options,value==label]->
                act (runCommand DialogAccept desktop {dialog=Just dg {fields=[ListBox prompt options index]}})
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
        (Session.operationProvider retry==expectedRetry && Session.operationProviderName retry==Just "Default" &&
         Session.operationCurrentProviderName retry==Nothing && stillDrafted &&
         "changed in another editor" `T.isInfixOf` status rejected && "Save under a new name" `T.isInfixOf` status rejected)

      _<-save second ["Default","changed-again","[\"--latest\"]","{\"TOKEN\":\"new-value\"}"] secondChanged
      pendingSelection<-submitLaunch first rejected retry (Session.SelectProvider "Default")
      (rejectedSelection,retrySelection)<-awaitRetry first pendingSelection
      check "a second concurrent change rejects selection without losing the unsaved launch"
        (Session.operationProvider retrySelection==expectedRetry && Session.operationProviderName retrySelection==Just "Default" &&
         "changed in another editor" `T.isInfixOf` status rejectedSelection)
      pendingOverwrite<-submitLaunch first rejectedSelection retrySelection (Session.SaveProvider Session.EditLaunch "Default" expectedRetry)
      (rejectedOverwrite,overwriteRetry)<-awaitRetry first pendingOverwrite
      check "reopening a retry does not authorize overwriting the newly saved launch"
        (Session.operationProvider overwriteRetry==expectedRetry && "already saved" `T.isInfixOf` status rejectedOverwrite)

      selectedAlternate<-save second ["Alternate"] secondChanged
      updatedAlternate<-save second ["Alternate","new-alternate","[]","{}"] selectedAlternate
      independent<-save second ["Independent"] updatedAlternate
      removal<-submitLaunch first rejectedOverwrite overwriteRetry (Session.RemoveProvider "Alternate")
      staleRemoval<-awaitNotice first "changed in another editor" removal
      fresh<-current first staleRemoval
      check "a stale removal preserves both the updated target and the retry"
        ("Alternate" `elem` Session.operationProviderNames fresh && Session.operationProvider fresh==expectedRetry)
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
        (Session.operationProvider afterRemoval==expectedRetry && Session.operationProviderRetry afterRemoval &&
         Session.operationProviderNames afterRemoval==["Default","Independent"] &&
         (rawRemoval >>= field "selected")==Just ("Independent"::T.Text))

      savedCopy<-save first ["Draft Copy","unsaved","[\"--keep\"]","{\"TOKEN\":\"unsaved-value\"}"] removed
      selectedCopy<-current first savedCopy
      keptDraft<-sameDraftRoot restored savedCopy
      saved<-decodeStrict' <$> BS.readFile file
      let launches=saved >>= field "launches"
      check "Save As commits the full retried launch and preserves the newer file and composer draft"
        (Session.operationProvider selectedCopy==expectedRetry && Session.operationProviderName selectedCopy==Just "Draft Copy" &&
         not (Session.operationProviderRetry selectedCopy) && keptDraft &&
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
        ("already saved" `T.isInfixOf` status rejected && Session.operationProviderSaveMode retry==Session.CreateLaunch &&
          Session.operationProvider retry==expectedRetry && Session.operationCurrentProviderName retry==Just "Default")
      duplicate<-submitLaunch runtime rejected retry (Session.SaveProvider (Session.operationProviderSaveMode retry) "Default" expectedRetry)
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

checks :: AllocationProfile -> IO ()
checks profile = (composerCodeChecks profile >>) $ withTextPresentation $ \presentation->
  let tickConversation=tickPresented presentation
  in bracket temporary removePathForcibly $ \root ->
  bracket (lookupEnv "XDG_CONFIG_HOME" <* setEnv "XDG_CONFIG_HOME" (root </> "config")) restore $ \_ ->
  bracket (lookupEnv "XDG_DATA_HOME" <* setEnv "XDG_DATA_HOME" (root </> "data")) (restoreEnvironment "XDG_DATA_HOME") $ \_ ->
  bracket (lookupEnv "THC_EDIT_SESSION" <* unsetEnv "THC_EDIT_SESSION") (restoreEnvironment "THC_EDIT_SESSION") $ \_ -> do
    let server=root </> "provider.py"
        logPath=root </> "messages.jsonl"
        source=root </> "Source.hs"
        secondSource=root </> "Second.hs"
        settings=root </> "config" </> "thc-edit"
        environment support=object ["THC_LOG" .= logPath,"THC_SOURCE" .= source,"THC_SECOND" .= secondSource,"THC_RESUME" .= support]
        send runtime "cancel" _ desktop=humanMenuAction runtime AgentCancel Nothing desktop
        send runtime "new" _ desktop=sessionMenuAction runtime AgentNew Nothing desktop
        send runtime "resume" _ desktop=sessionMenuAction runtime AgentResume Nothing desktop
        send runtime "load" (_:sid:_) desktop=sessionMenuAction runtime AgentResume (Just sid) desktop
        send runtime "configure" (_:command:args:env:_) desktop=humanMenuAction runtime AgentOptions (Just [command,args,env]) desktop
        send runtime "options" _ desktop=humanMenuAction runtime AgentOptions Nothing desktop
        send runtime "copy" _ desktop=do
          target<-captureConversationOperation runtime desktop >>= either (error . T.unpack) pure
          snd <$> textPresentationEffects presentation (conversationEffects runtime fallback) desktop [ConversationSessionAction (Session.CopyRawConversation (Session.operationReceipt target))]
        send runtime action values desktop=snd <$> textPresentationEffects presentation (conversationEffects runtime fallback) desktop [AgentAction action values]
        prompt runtime text=send runtime "send" ["0",text,"false","false","false"]
        questionTool runtime desktop args=do
          caller<-captureQuestionCaller runtime (AR.primaryAgent (conversationAgents runtime))
          case caller of
            Left err->pure (desktop,pure (Left err))
            Right context->do
              (asked,reply)<-questionReply runtime (Just context) desktop args
              shown<-case chatQuestion asked of
                Just q | chatQuestion desktop==Nothing->await runtime "prepared question body" (\d->maybe False ((==questionToken q).questionToken.fst) (activeWindow d >>= windowQuestion d)) asked
                _->pure asked
              pure (shown,reply)
        questionId reply=reply >>= either (error . T.unpack) (maybe (error "Missing questionId") pure . (field "questionId" :: Value -> Maybe Int))
        questionPoll runtime desktop ident=questionTool runtime desktop (object ["questionId" .= ident]) >>= snd
        await runtime label predicate desktop=do
          result<-timeout 8000000 (loop desktop)
          maybe (error ("Conversation timeout: "++label)) pure result
          where loop d=do
                  next<-tickConversation runtime d
                  if predicate next then pure next else threadDelay 10000 >> loop next
        bodyEdge runtime target end desktop=do
          let window=fromMaybe (error "Missing body edge window") (find ((==Just target).conversationTargetFor desktop) (windows desktop))
              selected=focusWindow (windowId window) desktop
              browsing=setComposerInput (composerBuffer selected) (composerSelection selected) False selected
              ready d=case (M.lookup target (conversationViews d),bodyViewportFor d target) of
                (Just view,Just viewport)->conversationCaretIntent view==Nothing && conversationRowShift view==0 &&
                  (if end then conversationAnchor view==FollowEnd && viewportAnchor viewport==FollowEnd else conversationAnchor view==viewportAnchor viewport)
                _->False
          await runtime (if end then "logical body End" else "logical body Home") ready (fst (runCommand (if end then CursorDocumentEnd False else CursorDocumentStart False) browsing))
        -- Retain only small observations, never the Desktop or its buffers.
        -- The callsite identifies which request a completion timeout belongs to.
        done :: HasCallStack => ConversationState -> Desktop -> IO Desktop
        done runtime desktop=do
          observed<-newIORef ("starting"::T.Text,Null)
          let stage name=modifyIORef' observed (\(_,facts)->(name,facts))
              loop d=do
                stage "ticking conversation"
                next<-tickConversation runtime d
                stage "reading owner settings"
                reply<-agentSettingsReply runtime next
                value<-reply >>= either (error . T.unpack) pure
                let agents=conversationAgents runtime
                stage "reading control state"
                control<-AH.agentControlPending (AR.agentHub agents) (AR.primaryAgent agents)
                delivery<-AR.primaryDeliveryActive agents
                facts<-evaluate (force (object
                  ["connected" .= (field "connected" value::Maybe Bool),"replying" .= (field "replying" value::Maybe Bool),
                   "queued" .= agentQueued next,"controlPending" .= control,"deliveryActive" .= delivery,
                   "dialog" .= (T.copy . T.take 80 . dialogTitle <$> dialog next),
                   "status" .= T.copy (T.take 256 (status next))]))
                writeIORef observed ("awaiting completion",facts)
                if field "replying" value==Just False && agentQueued next==0 then pure next
                  else threadDelay 10000 >> loop next
          result<-timeout 8000000 (loop desktop)
          case result of
            Just completed->pure completed
            Nothing->do
              observation<-readIORef observed
              error ("Conversation timeout: prompt completion; "++show observation++"\n"++prettyCallStack callStack)
        connectionState runtime connected label desktop=do
          observed<-newIORef Nothing
          result<-timeout 8000000 (loop observed desktop)
          case result of Just next->pure next; Nothing->readIORef observed >>= error . (("Conversation timeout: "++label++"; owning state ")++) . show
          where loop observed d=do
                  next<-tickConversation runtime d
                  reply<-agentSettingsReply runtime next
                  value<-reply >>= either (error . T.unpack) pure
                  let agents=conversationAgents runtime
                      hub=AR.agentHub agents
                      primary=AR.primaryAgent agents
                  configuration<-AH.agentConfiguration hub primary
                  control<-AH.agentControlPending hub primary
                  current<-case configuration of Right (receipt,_)->AH.agentConfigurationCurrent hub receipt; Left _->pure False
                  writeIORef observed (Just (field "connected" value::Maybe Bool,field "replying" value::Maybe Bool,
                    agentQueued next,current,control,dialogTitle <$> dialog next,status next))
                  if field "connected" value==Just connected && field "replying" value==Just False &&
                      agentQueued next==0 && (not connected || current && not control)
                    then pure next else threadDelay 10000 >> loop observed next
        waitingPrompt runtime label desktop=do
          started<-submit runtime QuerySubmit (draftAt (newBuffer "wait") (Selection 4 4) desktop)
          -- Clearing this submitted draft acknowledges its own send admission;
          -- replying alone would also include context/provider preparation.
          await runtime label (\d->bufferLength (composerBuffer d)==0 && agentReplying d) started
        modal runtime=await runtime "approval dialog" (maybe False isApproval . dialog)
        actDialog runtime button desktop=case dialog desktop of
          Nothing -> error "Expected conversation approval"
          Just dg -> let (changed,effects)=submitDialog button dg desktop in snd <$> conversationEffects runtime fallback changed effects
        escape runtime desktop=tickConversation runtime (fst (handleEvent (V.EvKey V.KEsc []) desktop))
        configure runtime support=send runtime "configure" ["0","python3",json [server],json (environment support)]
        logged=readMessages logPath
        response ident=do entries<-logged; pure (findResponse ident entries)
        sourceDocument desktop=case [doc | doc<-M.elems (buffers desktop),fmap filePath (documentFile doc)==Just source] of
          doc:_ -> doc
          [] -> error "Source document missing"
        focusSource desktop=case [w | w<-windows desktop,Just bid<-[bufferId w],Just doc<-[M.lookup bid (buffers desktop)],fmap filePath (documentFile doc)==Just source] of
          w:_ -> focusWindow (windowId w) desktop
          [] -> error "Source window missing"
    check "token counts use compact rounded SI units"
      (map formatTokenCount [0,999,1000,1234,9999,12345,148000,999500,1234567,2400000000]
        ==["0","999","1k","1.2k","10k","12k","148k","1M","1.2M","2.4G"])
    do
      let noon=UTCTime (fromGregorian 2026 9 30) (secondsToDiffTime (16*3600))
          zone=minutesToTimeZone (-240)
      check "timestamps appear only after five-minute gaps, in local time"
        (pauseLabel Nothing noon zone==Nothing && pauseLabel (Just noon) (addUTCTime 299 noon) zone==Nothing &&
         pauseLabel (Just noon) (addUTCTime 300 noon) zone==Just "Sep 30, 12:05")
      check "timestamps are centered and clipped to narrow windows"
        (styledContents (renderTimestamp 20 "12:05")=="       12:05" && styledLength (renderTimestamp 3 "12:05")==3)
      let tag ident=map (\(c,s) -> (c,case s of BubbleText _ out base -> BubbleText ident out base; _ -> s))
          cells=renderReply False 54 True "one"++styledText Plain "\n\n"++renderTimestamp 54 "12:05"++styledText Plain "\n"++tag 1 (renderReply False 54 False "two")
      preparedCopy<-W.prepareSemanticTextWindow "Conversation" cells
        (W.TextSemantics (W.CopyMessages W.UserBotAttribution) Nothing Vec.empty Vec.empty W.ReadableWindow Vec.empty Vec.empty Vec.empty) >>= either (error.T.unpack) pure
      withEditorBodyFixture "" preparedCopy (initialDesktop (60,18)) $ \base->do
        let chat=draftAt (newBuffer "draft") (Selection 2 2) base
            positions ident=[(start,end) | (start,end,BubbleText j _ _)<-styleRanges cells,j==ident]
            a=case positions 0 of (start,_):_->start; []->error "first bubble source range missing"
            z=snd (last (positions 1))
            copiedReply x y=W.copyPreparedSelection preparedCopy (min x y) (max x y)
        check "single-bubble copies omit speaker names and decoration"
          (copiedReply a (a+3)=="one" && copiedReply (a+1) (a+3)=="ne")
        check "cross-bubble copies label speakers and omit timestamps and furniture"
          (copiedReply 0 (styledLength cells)=="User: one\n\nBot: two" && copiedReply z a=="User: one\n\nBot: two")
        let w=fromMaybe (error "conversation window") (activeWindow chat)
            b=W.preparedWindowText preparedCopy
            clickAt p state=let (row,col)=windowTextPosition chat w b p in fst (handleEvent (V.EvMouseDown (left (bounds w)+1+col) (top (bounds w)+1+row) V.BLeft []) state)
            dragging=clickAt z (clickAt a chat)
            released=fst (handleEvent (V.EvMouseUp 0 0 (Just V.BLeft)) dragging)
            (start,end)=maybe (0,0) (ordered . selection) (activeWindow released)
        preservedDraft<-sameDraftRoot chat released
        check "dragging across bubbles preserves the draft caret and copies only message text"
          (composerFocused released && preservedDraft && composerSelection released==Selection 2 2 && W.copyPreparedSelection preparedCopy start end=="User: one\n\nBot: two")
    let renderedReply width outgoing=styledContents . renderReply False width outgoing
    check "short bubbles occupy one row with outward tails"
      (renderedReply 30 True "hello"==T.replicate 22 " "<>"▐hello▛◤" && renderedReply 30 False "hello"=="◥▜hello▌")
    check "outgoing bubble is black on VGA cyan"
      (hasStyledChar 'h' (BubbleText 0 True Plain) (renderReply False 30 True "hello"))
    check "agent prose and code retain their styles inside bubbles"
      (hasStyledChar 'h' (BubbleText 0 False Plain) (renderReply False 30 False "hello") && hasStyledChar '4' (BubbleText 0 False (CodeStyle False Number)) (renderReply False 30 False "```haskell\nx = 42\n```"))
    forM_ [False,True] $ \outgoing -> do
      let sourceText="```haskell\nx = 42\n```"
          cells=renderReply False 40 outgoing sourceText
          firstRow=case splitStyled cells of row:_->row; []->error "leading code panel row missing"
          codeCell (_,BubbleText _ _ (CodeStyle _ _))=True
          codeCell _=False
          copied=T.concat [text | (text,BubbleText _ _ _)<-cells]
      check "leading code panels leave the bubble top edge clear"
        (not (any codeCell firstRow) && any codeCell cells)
      check "leading code panel spacing is decoration, not copied text"
        (copied==styledContents (renderMarkdown 35 sourceText))
    forM_ [False,True] $ \graphical -> forM_ [False,True] $ \outgoing -> forM_ [8,40,100] $ \width ->
      forM_ ["```haskell\nx = 42\n```","Before\n\n```sh\nprintf hello\n```"] $ \sourceText -> do
        let cells=renderReply graphical width outgoing sourceText
            lastRow=last (splitStyled cells)
            codeCell (_,BubbleText _ _ (CodeStyle _ _))=True
            codeCell _=False
        check "trailing code panels leave the bubble bottom edge clear"
          (not (any codeCell lastRow) && any codeCell cells)
        check "code panel margins leave copied contents unchanged"
          (T.concat [text | (text,BubbleText _ _ _)<-cells]==styledContents (renderMarkdown (width-5) sourceText))
    forM_ [1,2,5,6,8,30,80] $ \width -> forM_ [False,True] $ \outgoing -> do
      let rendered=renderedReply width outgoing "Wide 界 words é and more words"
      check "bubbles wrap within the window width"
        (all (\row -> displayColumn row (T.length row)<=width || width==1 && displayColumn row (T.length row)==2) (T.lines rendered))
      check "bubble wrapping retains combining marks" (not ("\ń" `T.isInfixOf` rendered))
    let permissionBase=initialDesktop (80,25)
        permissionMenu=[title | ("Options",_,items)<-menus,MenuItem title _ AgentPermissions<-items]
        chooser=Dialog "Agent Permissions" (PermissionDialog "settings") [ListBox "Tool" ["tool"<>T.pack (show n) | n<-[0..39::Int]] 0] 0 ["Edit","Close"] []
        chooseLast=foldl (\d _->fst (handleEvent (V.EvKey V.KDown []) d)) permissionBase {dialog=Just chooser} [1..39::Int]
        permissionApproval=Dialog "Allow tool?" (PermissionDialog "approve:fixture") [] 0 ["Allow once","Deny"] ["Tool: editor_file"]
    check "Options menu uses exact Agent Permissions label" (permissionMenu==["Agent Permissions"] && snd (runCommand AgentPermissions permissionBase)==[PermissionAction "show" []])
    check "permission tool chooser paginates all entries" ("tool39" `T.isInfixOf` snapshot chooseLast && snd (handleEvent (V.EvKey V.KEnter []) chooseLast)==[PermissionAction "settings" ["0","39"]])
    check "Escape explicitly denies permission requests" (snd (handleEvent (V.EvKey V.KEsc []) permissionBase {dialog=Just permissionApproval})==[PermissionAction "approve:fixture" ["1"]])
    let modeDialog=Dialog "Agent Permissions" (PermissionDialog "set:editor_file") [Radio "Permission" ["Enable","Prompt","Disable"] 2] 0 ["Save","Back"] []
    check "permission mode submission includes selected radio" (snd (submitDialog 0 modeDialog permissionBase {dialog=Just modeDialog})==[PermissionAction "set:editor_file" ["0","2"]])
    let draftBase=initialDesktop (90,30)
        isLeft (Left _)=True
        isLeft _=False
        clickAction runtime=clickActionBeforeTick runtime True
        clickActionBeforeTick runtime settle action desktop=case [(a,values) | (a,_,name,values)<-conversationActions desktop,name==action] of
          (offset,_):_ -> do
            let win=fromMaybe (error "question window") (activeWindow desktop)
                body=fromMaybe (error "question body") (windowPluginText desktop win)
                (row,column)=windowTextPosition desktop win (W.preparedWindowText body) offset
                (changed,effects)=handleEvent (V.EvMouseDown (left (bounds win)+1+column) (top (bounds win)+1+row-scrollRow win) V.BLeft []) desktop
            next<-snd <$> conversationEffects runtime fallback changed effects
            if settle then case conversationBodySnapshot (conversationTarget desktop) desktop of
              Just previous | action `elem` ["toggle-activity","toggle-tool-run"]->await runtime "expanded body" (\d->conversationBodySnapshot (conversationTarget desktop) d/=Just previous) next
              Just previous | action `elem` ["question-submit","question-cancel"],chatQuestion next==Nothing->
                await runtime "retired question body" (\d->conversationBodySnapshot (conversationTarget desktop) d/=Just previous &&
                  maybe True ((==Nothing).hostBodyQuestionToken) (activeWindow d >>= windowConversationControls d)) next
              _->tickConversation runtime next
            else pure next
          _ -> error ("Missing inline action "++T.unpack action)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      let longReply=T.unwords (replicate 90 "window-width")
          rawShell="printf '%s\\n' 'literal λ'\n\tprintf 'tail  '  \n"
          question=longReply<>"\n\n```sh\n"<>rawShell<>"```"
      (initial,_)<-questionTool runtime (initialDesktop (80,25)) (object ["question" .= question])
      forM_ [150,32,120] $ \columns -> do
        let resized=modifyActive (\w->w {bounds=Rect 0 1 columns 23}) initial {screenSize=(columns,25)}
        (_,pending)<-conversationEffects runtime fallback resized []
        reflowed<-await runtime "resized question body" (bodyAtWidth "") pending
        let prepared=targetBody "" reflowed
            bubbleRows=[T.concat [text | (text,BubbleText _ _ _) <- row] | row<-splitStyled (bodyHighlight prepared)]
            nonempty=filter (not . T.null) bubbleRows
        check "background chat preparation adopts the resized window width"
          (maximum (0:map T.length nonempty)>columns-22 && all ((<=columns-2).T.length) nonempty)
        let browsing=(setComposerInput (composerBuffer reflowed) (composerSelection reflowed) False reflowed) {chatQuestion=fmap (\q->q {questionFocused=False}) (chatQuestion reflowed)}
            caretReady d=maybe False ((==Nothing).conversationCaretIntent) (M.lookup "" (conversationViews d))
        ended<-await runtime "resized shell at logical End" caretReady (fst (runCommand (CursorDocumentEnd False) browsing))
        let visible=targetBody "" ended
            blockRows=[(a,z) | (a,z,BubbleText _ _ (CodeStyle True _))<-styleRanges (bodyHighlight visible)]
            blocks=bodyShellBlocks visible
        check "reflow preserves the whole shell source and maps its decorated cells"
          (map (\(_,_,dialect,raw)->(dialect,raw)) blocks==[("sh",rawShell)] &&
           all (\(a,z)->any (\(start,end,_,_)->a>=start && z<=end) blocks) blockRows)
        first<-await runtime "logical transcript Home" caretReady (fst (runCommand (CursorDocumentStart False) ended))
        selected<-await runtime "logical transcript Shift End" caretReady (fst (runCommand (CursorDocumentEnd True) first))
        let (pendingCopy,copyEffects)=runCommand Copy selected
        (_,capturedCopy)<-textPresentationEffects presentation fallback pendingCopy copyEffects
        copied<-await runtime "logical transcript copy" (T.isInfixOf "window-width".clipboard) capturedCopy
        check "copy after chat reflow still excludes bubble furniture"
          ("window-width" `T.isInfixOf` clipboard copied && not ("┌" `T.isInfixOf` clipboard copied) && not ("```" `T.isInfixOf` clipboard copied))
        stable<-tickConversation runtime reflowed
        check "timer tick keeps adopted body identity stable" (conversationBodySnapshot "" stable==Just prepared)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      let sourceText="# Alpha界Beta Gamma界Delta Epsilon Zeta Eta Theta\n\n"<>T.unwords (replicate 80 "following")
          base=(initialDesktop (32,18)) {wideSectionTitles=True}
          caretReady d=maybe False ((==Nothing).conversationCaretIntent) (M.lookup "" (conversationViews d))
          retained d=fromMaybe (error "wide heading target") (M.lookup "" (conversationViews d))
          geometry d=case (activeWindow d,bodyViewportFor d "") of
            (Just w,Just viewport) | Just body<-windowPluginText d w->
              windowTextRows d w (W.preparedWindowText body)==Vec.length (viewportRows viewport)
            _->False
      (asked,_)<-questionTool runtime base (object ["question" .= sourceText])
      let browsing=(setComposerInput (composerBuffer asked) (composerSelection asked) False asked) {chatQuestion=fmap (\q->q {questionFocused=False}) (chatQuestion asked)}
      first<-await runtime "wide heading Home" caretReady (fst (runCommand (CursorDocumentStart False) browsing))
      let previous=conversationBodySnapshot "" first
      scrolled<-await runtime "wide heading next physical row" (\d->conversationRowShift (retained d)==0 && conversationBodySnapshot "" d/=previous) (changeScroll True 1 first)
      check "conversation wide headings budget physical rows and retain the next logical row"
        (geometry first && geometry scrolled && case conversationAnchor (retained scrolled) of
          At (QuestionPoint _ 0 scalar)->scalar>0
          AtRow (QuestionPoint _ 0 scalar) _->scalar>0
          _->False)
      let selected=fst (runCommand (CursorDown True) (fst (runCommand (CursorRowStart False) scrolled)))
          logicalSelection=conversationReplySelection (retained selected)
          resized=modifyActive (\w->w {bounds=(bounds w) {width=40}}) selected {screenSize=(40,18)}
      reflowed<-await runtime "wide heading anchored resize" (bodyAtWidth "") resized
      check "wide heading resize preserves logical selection and mapped paint"
        (geometry reflowed && conversationReplySelection (retained reflowed)==logicalSelection &&
          maybe False (not . null) (activeWindow reflowed >>= conversationPaintSelection reflowed))
      let draftCopy=fst (runCommand SelectAll (draftAt (newBuffer "draft-copy") (Selection 10 10) reflowed))
          (copiedDraft,draftEffects)=runCommand Copy draftCopy
          answerCopy=reflowed {chatQuestion=fmap (\q->q {questionFocused=True,questionChoice=Nothing,
            questionBuffer=newBuffer "answer-copy",questionSelection=Selection 0 11}) (chatQuestion reflowed)}
          (copiedAnswer,answerEffects)=runCommand Copy answerCopy
      check "retained transcript selection does not steal draft or question copy"
        (clipboard copiedDraft=="draft-copy" && null draftEffects && clipboard copiedAnswer=="answer-copy" && null answerEffects)
      let pageOnce=fst (runCommand (CursorPageDown True) reflowed)
          pageTwice=fst (runCommand (CursorPageDown True) pageOnce)
      check "pending page movement retains repeated input"
        (conversationRowShift (retained pageOnce)>0 && conversationRowShift (retained pageTwice)==2*conversationRowShift (retained pageOnce))
      let shownPoint k d=do
            viewport<-bodyViewportFor d ""
            row<-viewportRows viewport Vec.!? (viewportScroll viewport+k)
            bodyRowPoint row
          bodyRows d=maybe 0 (pluginBodyRows d) (activeWindow d)
      pagedDown<-await runtime "wide heading Page Down" caretReady (fst (runCommand (CursorPageDown False) reflowed))
      pagedUp<-await runtime "wide heading Page Up" caretReady (fst (runCommand (CursorPageUp False) pagedDown))
      check "page movement from below the top keeps one overlap row of the body above the composer"
        (maybe False (\w->pluginBodyRows reflowed w<height (bounds w)-2 && fst (windowTextPosition reflowed w (W.preparedWindowText (targetBody "" reflowed)) (caret (selection w)))>scrollRow w) (activeWindow reflowed) &&
         shownPoint 0 pagedDown/=Nothing && shownPoint 0 pagedDown==shownPoint (bodyRows reflowed-1) reflowed && shownPoint 0 pagedUp==shownPoint 0 reflowed)
      following<-await runtime "wide heading End before paging" caretReady (fst (runCommand (CursorDocumentEnd False) reflowed))
      endDown<-await runtime "wide heading Page Down at End" caretReady (fst (runCommand (CursorPageDown False) following))
      let pendingUp=fst (runCommand (CursorPageUp False) following)
      endUp<-await runtime "wide heading Page Up from End" caretReady pendingUp
      endAgain<-await runtime "wide heading opposite pages at End" caretReady (fst (runCommand (CursorPageDown False) pendingUp))
      check "page movement at the followed end keeps the end caret and pages back with one overlap row"
        (conversationAnchor (retained following)==FollowEnd && conversationReplySelection (retained endDown)==conversationReplySelection (retained following) &&
         conversationReplySelection (retained endAgain)==conversationReplySelection (retained following) &&
         shownPoint 0 following/=Nothing && shownPoint (bodyRows following-1) endUp==shownPoint 0 following)
      paged<-await runtime "wide heading Shift Page Down" caretReady pageTwice
      check "page movement preserves an offscreen logical extension anchor"
        (case (logicalSelection,conversationReplySelection (retained paged)) of
          (Just (BodySelection a _),Just (BodySelection b z))->a==b && z>b
          _->False)
    forM_ [32,120,150] $ \columns -> do
      let outgoing=renderReply False columns True (T.unwords (replicate 90 "window-width"))
          incoming=renderReply False columns False (T.unwords (replicate 90 "window-width"))
          firstRow cells=case splitStyled cells of row:_->row; []->error "wide reply row missing"
      check "wide user bubbles anchor on the right and replies on the left"
        (styledLength (firstRow outgoing)==columns && maybe False (\(_,style)->case style of BubbleText _ False _->False; _->True) (listToMaybe incoming) &&
         maximum (map (styledLength . filter (\(_,style)->case style of BubbleText{}->True; _->False)) (splitStyled incoming))>columns-20)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      agents <- send runtime "directory" [] savedDraft
      check "Agents directory exposes an explicit reconnect action"
        (maybe False (elem "Reconnect" . buttons) (dialog agents))
      recovered<-recoveredBody "Recovered user and agent transcript" savedDraft
      idle<-tickConversation runtime recovered
      resized<-tickConversation runtime idle {screenSize=(100,35)}
      sourceSame<-sameBufferVersions recovered resized
      draftSame<-sameDraftRoot recovered resized
      check "idle fresh conversation runtime preserves recovered transcript and draft"
        (sourceSame && draftSame && conversationText resized=="Recovered user and agent transcript" && composerSelection resized==composerSelection recovered)
      shown<-send runtime "show" [] resized
      shownSources<-sameBufferVersions recovered shown
      shownDraft<-sameDraftRoot recovered shown
      check "opening a recovered conversation preserves its transcript and draft"
        (shownSources && shownDraft && conversationText shown=="Recovered user and agent transcript" && map windowId (windows shown)==map windowId (windows recovered) && composerSelection shown==composerSelection recovered && composerFocused shown)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      (asked,reply)<-questionTool runtime savedDraft (object ["question" .= ("Question presentation identity"::T.Text),"choices" .= (["First","Second"]::[T.Text])])
      _<-questionId reply
      let q=fromMaybe (error "Missing presentation question") (chatQuestion asked)
          bodyFocused=(setComposerInput (composerBuffer asked) (composerSelection asked) False asked) {chatQuestion=Just q {questionFocused=False}}
          endSettled d=case (M.lookup "" (conversationViews d),bodyViewportFor d "") of
            (Just view,Just viewport)->conversationAnchor view==FollowEnd && conversationRowShift view==0 &&
              conversationCaretIntent view==Nothing && viewportAnchor viewport==FollowEnd
            _->False
      ended<-await runtime "settled question viewport" endSettled (fst (runCommand (CursorDocumentEnd False) bodyFocused))
      let focused=setComposerInput (composerBuffer ended) (composerSelection ended) True ended
          answer=(newBuffer "kept answer") {saved=error "Question presentation forced saved answer",
            undoStack=error "Question presentation forced answer Undo",redoStack=error "Question presentation forced answer Redo"}
          poisoned=focused {chatQuestion=Just q {questionBuffer=answer}}
          questionBody d=targetBody "" d
      first<-tickConversation runtime poisoned
      let originalIdentity=questionBody first
      unchanged<-tickConversation runtime first
      let unchangedIdentity=questionBody unchanged
      check "unchanged question redraw never compares retained answer history"
        (originalIdentity==unchangedIdentity && map scrollRow (windows first)==map scrollRow (windows unchanged))
      let replacement=newBuffer "fresh answer"
          replaced=unchanged {chatQuestion=Just q {questionBuffer=replacement}}
      redrawn<-tickConversation runtime replaced
      let replacementIdentity=questionBody redrawn
      check "equal-revision answer replacement paints live input without rebuilding history"
        (revision answer==revision replacement && originalIdentity==replacementIdentity &&
          "fresh answer" `T.isInfixOf` snapshot redrawn && not ("kept answer" `T.isInfixOf` snapshot redrawn))
      selected<-clickAction runtime "question-choice" redrawn
      let selectedIdentity=questionBody selected
      check "direct choice click paints its marker without rebuilding history"
        (selectedIdentity==originalIdentity && "(*) First" `T.isInfixOf` snapshot selected)
      custom<-clickAction runtime "question-input" selected
      let entered=custom {chatQuestion=fmap (\value->value {questionBuffer=newBuffer "界λ",questionSelection=Selection 2 2}) (chatQuestion custom)}
      live<-tickConversation runtime entered
      let win=fromMaybe (error "Missing projected window") (activeWindow live)
      case questionInputGeometry live win of
        Nothing->error "Missing live question geometry"
        Just (rect,_,_)->do
          let (clicked,effects)=handleEvent (V.EvMouseDown (left rect+2) (top rect) V.BLeft []) live
          hit<-snd <$> conversationEffects runtime fallback clicked effects
          check "live wide answer shares cursor, hit and private cell geometry"
            (renderCursor live==V.Cursor (left rect+3) (top rect) &&
              maybe False ((==Selection 1 1).questionSelection) (chatQuestion hit) &&
              "界λ" `T.isInfixOf` snapshot live && all (\x->not (readableAt live x (top rect))) [left rect..left rect+2])
          let marked=live {chatQuestion=fmap (\value->value {questionBuffer=newBuffer (T.replicate 33 "\x301"<>"private"),questionSelection=Selection 0 0}) (chatQuestion live)}
          font<-loadFont
          captured<-ScreenCapture.capture font marked False >>= either (error . T.unpack) pure
          let capturedText=do
                blocks<-field "content" captured
                block<-listToMaybe blocks
                encoded<-field "text" block
                metadata<-decodeStrict' (TE.encodeUtf8 encoded)
                field "text" metadata
          let guardCell text=T.index (T.lines text!!top rect) (left rect-1)
          check "capture hides leading answer fragments joined to the label guard cell"
            (guardCell (snapshot marked {streamerMode=True})=='�' &&
              not (readableAt marked (left rect-1) (top rect)) &&
              maybe False (\text->guardCell text==' ' && not ("private" `T.isInfixOf` text)) capturedText)
          let inputRow=top rect-top (bounds win)-1+scrollRow win
              oneRow=ensureQuestionVisible (modifyActive (\w->w {bounds=(bounds w) {height=4},scrollRow=inputRow+1}) live)
              shortWindow=fromMaybe (error "Missing one-row question window") (activeWindow oneRow)
          check "one-row body reveals the actual answer before Submit"
            (pluginBodyRows oneRow shortWindow==1 &&
              case questionInputGeometry oneRow shortWindow of
                Just (input,_,_)->top input==top (bounds shortWindow)+1
                _->False)
          let spacer=top (bounds win)+1+pluginBodyRows live win
              (_,outside)=handleEvent (V.EvMouseDown (left rect) spacer V.BLeft []) live
          check "question controls do not hit the reserved composer spacer"
            (not (any (\effect->case effect of AgentAction action _->"question-" `T.isPrefixOf` action; _->False) outside))
      replacementBody<-W.prepareTextWindow "Replacement" "different immutable body"
      let reference=fromMaybe (error "missing body ref") (M.lookup "" (conversationViews live) >>= conversationBodyRef)
          restyled=live {pluginWindows=M.insert reference replacementBody (pluginWindows live)}
      check "restyled body cannot reuse question projection or accept stale input"
        (case questionInputGeometry live win of
          Just (rect,_,_)->case (windowQuestion restyled win,conversationClick (left rect) (top rect) win restyled) of
            (Nothing,Nothing)->True
            _->False
          _->False)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      (_,anonymous)<-questionReply runtime Nothing savedDraft (object ["question" .= ("Anonymous question"::T.Text)])
      refused<-timeout 100000 anonymous
      check "anonymous ask_user cannot acquire a private answer" (case refused of Just (Left _)->True; _->False)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      (asked,answer)<-questionTool runtime savedDraft (object ["question" .= ("Pick a direction"::T.Text),"choices" .= (["Left","Right"]::[T.Text])])
      check "ask_user renders inline choices and custom entry without a modal" (dialog asked==Nothing && chatQuestion asked/=Nothing && all (`T.isInfixOf` conversationText asked) ["Pick a direction","Left","Right","Other:","Submit answer","Cancel"])
      check "question footer describes answer actions" ("Enter Answer" `T.isInfixOf` snapshot asked && not ("Session: not connected" `T.isInfixOf` conversationText asked))
      draftKept<-sameDraftRoot savedDraft asked
      check "ask_user preserves the existing draft and caret" (draftKept && composerSelection asked==composerSelection savedDraft)
      (duplicate,refused)<-questionTool runtime asked (object ["question" .= ("Another?"::T.Text)])
      check "only one human question can wait" . (&& (fmap questionToken (chatQuestion duplicate)==fmap questionToken (chatQuestion asked))) . isLeft =<< refused
      created<-timeout 100000 answer
      ident<-case created of Just (Right value)->maybe (error "Missing immediate questionId") pure (field "questionId" value :: Maybe Int); _->error "ask_user did not return pending immediately"
      check "question creation is immediately pending" (case created of Just (Right value)->field "status" value==Just ("pending"::T.Text); _->False)
      (_,anonymousPoll)<-questionReply runtime Nothing asked (object ["questionId" .= ident])
      check "anonymous callers cannot retrieve authenticated questions" . isLeft =<< anonymousPoll
      foreignCaller<-captureQuestionCaller runtime (AH.AgentId "unrelated-agent")
      check "another actor cannot acquire a private question caller receipt" (case foreignCaller of Left _->True; _->False)
      selected<-clickAction runtime "question-choice" asked
      check "choice click waits for explicit submit" (maybe False ((==Just 0).questionChoice) (chatQuestion selected))
      pending<-questionPoll runtime selected ident
      check "pending result excludes choice and draft" (pending==Right (object ["questionId" .= ident,"status" .= ("pending"::T.Text)]))
      (_,mixed)<-questionTool runtime selected (object ["questionId" .= ident,"question" .= ("replacement"::T.Text)])
      check "question retrieval cannot also replace the question" . isLeft =<< mixed
      submitted<-clickAction runtime "question-submit" selected
      choiceReply<-questionPoll runtime submitted ident
      check "choice response is retained for the requesting actor" (case choiceReply of Right value->field "status" value==Just ("answered"::T.Text) && field "answer" value==Just ("Left"::T.Text) && field "custom" value==Just False; _->False)
      repeated<-questionPoll runtime submitted ident
      check "polling is stable and does not duplicate the transcript" (repeated==choiceReply && T.count "Pick a direction" (conversationText submitted)==1)
      draftAfterAnswer<-sameDraftRoot savedDraft submitted
      check "answer removes the inline form and preserves draft" (chatQuestion submitted==Nothing && draftAfterAnswer && composerSelection submitted==composerSelection savedDraft)
      (custom,customReply)<-questionTool runtime savedDraft (object ["question" .= ("Your answer?"::T.Text)])
      customId<-questionId customReply
      let typed=foldl (\desktop c->fst (handleEvent (V.EvKey (V.KChar c) []) desktop)) custom ("custom λ"::String)
          (sending,effects)=handleEvent (V.EvKey V.KEnter []) typed
      stillPending<-questionPoll runtime typed customId
      check "typed draft stays private until submitted" (stillPending==Right (object ["questionId" .= customId,"status" .= ("pending"::T.Text)]))
      sent<-snd <$> conversationEffects runtime fallback sending effects
      result<-questionPoll runtime sent customId
      draftAfterText<-sameDraftRoot savedDraft sent
      check "free text answers preserve Unicode and the ordinary draft" (case result of Right value->field "answer" value==Just ("custom λ"::T.Text) && draftAfterText; _->False)
      (cancelledQuestion,cancelledReply)<-questionTool runtime savedDraft (object ["question" .= ("Cancel me"::T.Text)])
      cancelId<-questionId cancelledReply
      cancelledDesktop<-clickAction runtime "question-cancel" cancelledQuestion
      cancelledResult<-questionPoll runtime cancelledDesktop cancelId
      check "inline Cancel stores an explicit terminal result" (chatQuestion cancelledDesktop==Nothing && case cancelledResult of Right value->field "status" value==Just ("cancelled"::T.Text) && (field "answer" value :: Maybe T.Text)==Nothing; _->False)
      (disconnected,disconnectedReply)<-questionTool runtime savedDraft (object ["question" .= ("Requester leaves"::T.Text)])
      disconnectedId<-questionId disconnectedReply
      cleaned<-send runtime "cancel" [] disconnected
      ended<-questionPoll runtime cleaned disconnectedId
      check "explicit conversation cancellation retires the pending question" (chatQuestion cleaned==Nothing && case ended of Right value->field "status" value==Just ("cancelled"::T.Text); _->False)
      forM_ [1..65::Int] $ \_->do
        (fresh,reply)<-questionTool runtime savedDraft (object ["question" .= ("Bounded result"::T.Text)])
        _<-questionId reply
        _<-clickAction runtime "question-cancel" fresh
        pure ()
      expired<-questionPoll runtime cleaned ident
      check "old terminal results explicitly expire" (case expired of Left reason->"expired" `T.isInfixOf` reason; _->False)
      let narrow=initialDesktop (40,12)
      (manyChoices,_)<-questionTool runtime narrow (object ["question" .= ("Choose"::T.Text),"choices" .= (T.replicate 100 "z":["Option "<>T.pack (show n) | n<-[1..11::Int]])])
      let choiceVisible d=case activeWindow d of
            Just window | Just prepared<-windowPluginText d window->any (\(a,_,action,values)->
              action=="question-choice" && last values=="0" &&
              let row=fst (windowTextPosition d window (W.preparedWindowText prepared) a)
              in row>=scrollRow window && row<scrollRow window+pluginBodyRows d window) (conversationActions d)
            _->False
      visibleChoice<-await runtime "first choice projection" choiceVisible (fst (handleEvent (V.EvKey V.KDown []) manyChoices))
      let active=fromMaybe (error "question window") (activeWindow visibleChoice)
          body=targetBody "" visibleChoice
          choiceRows=[fst (windowTextPosition visibleChoice active (W.preparedWindowText body) a) | (a,_,action,values)<-conversationActions visibleChoice,action=="question-choice",last values=="0"]
      check "keyboard choices stay visible in a small conversation window" (case choiceRows of row:_->row>=scrollRow active && row<scrollRow active+pluginBodyRows visibleChoice active; _->False)
      check "long choice labels wrap without being discarded" (T.count "z" (conversationText visibleChoice)==100)
      let inputRequested=fst (handleEvent (V.EvKey V.KUp []) visibleChoice)
          bodyFocused=(setComposerInput (composerBuffer inputRequested) (composerSelection inputRequested) False inputRequested)
            {chatQuestion=fmap (\q->q {questionFocused=False}) (chatQuestion inputRequested)}
          endSettled d=case (M.lookup "" (conversationViews d),bodyViewportFor d "") of
            (Just view,Just viewport)->conversationAnchor view==FollowEnd && conversationRowShift view==0 &&
              conversationCaretIntent view==Nothing && viewportAnchor viewport==FollowEnd
            _->False
      endedInput<-await runtime "settled custom input viewport" endSettled (fst (runCommand (CursorDocumentEnd False) bodyFocused))
      customInput<-tickConversation runtime (setComposerInput (composerBuffer endedInput) (composerSelection endedInput) True endedInput)
        {chatQuestion=fmap (\q->q {questionFocused=True}) (chatQuestion endedInput)}
      let customBody=targetBody "" customInput
          browsing=modifyActive (\w->w {scrollRow=0}) customInput
      retainedScroll<-tickConversation runtime browsing
      check "idle question overlay preserves manual history scrolling"
        (maybe False ((==0).scrollRow) (activeWindow retainedScroll))
      typedInput<-tickConversation runtime (fst (handleEvent (V.EvKey (V.KChar 'x') []) retainedScroll))
      let inputWindow=fromMaybe (error "question input window") (activeWindow typedInput)
          inputBody=targetBody "" typedInput
          inputSame=customBody==inputBody
      check "typing reveals an already-focused answer without reflowing history"
        (inputSame && case questionInputGeometry typedInput inputWindow of
          Just (rect,_,_)->top rect>top (bounds inputWindow) && top rect<top (bounds inputWindow)+1+pluginBodyRows typedInput inputWindow
          _->False)
      smallCancelled<-clickAction runtime "question-cancel" typedInput
      check "small-window custom input leaves Cancel reachable" (chatQuestion smallCancelled==Nothing)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime->
      Tool.withTools [] QuestionTools.tools $ \tools->do
        check "question metadata describes a local nondestructive state change"
          (case Tool.toolDefinitions tools of
            [definition]->field "annotations" definition==Just (object ["readOnlyHint" .= False,"destructiveHint" .= False,"openWorldHint" .= False])
            _->False)
        let path=root </> "question-permissions.toml"
        retired<-Permissions.withPermissionsAt path (Tool.toolDefinitions tools) $ \permissions->do
          preparedDraft<-send runtime "show" [] draftBase
          let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
          bound<-captureQuestionCaller runtime (AR.primaryAgent (conversationAgents runtime)) >>= either (error . T.unpack) pure
          let primary=AR.primaryAgent (conversationAgents runtime)
              actor=fmap (() <$) (AH.statusAgent (AR.agentHub (conversationAgents runtime)) (AH.Agent primary) primary)
              questionService=questionServices runtime bound permissions actor
              service=Just questionService
              call desktop arguments use=withAsync (Tool.callTool tools service "ask_user" arguments) $ \worker->do
                let loop current=do
                      result<-poll worker
                      case result of
                        Just _->pure current
                        Nothing | Just dg<-dialog current, PermissionDialog action<-purpose dg, "approve:" `T.isPrefixOf` action->pure current
                                | otherwise->threadDelay 1000 >> Permissions.tickPermissions permissions current >>= loop
                shown<-timeout 3000000 (loop desktop) >>= maybe (error "Question permission dispatch did not settle") pure
                use shown worker
              approve desktop=case dialog desktop of
                Just dg->let (next,effects)=submitDialog 0 dg desktop in snd <$> Permissions.policyEffects permissions fallback next effects >>= settleDialog permissions dg
                Nothing->error "Missing question permission review"
          check "public question tool requires the authenticated service" . isLeft =<<
            Tool.callTool tools Nothing "ask_user" (object ["question" .= ("Anonymous"::T.Text)])
          forM_ [Questions.CreateQuestion "" [],Questions.CreateQuestion (T.replicate 4097 "x") [],
                 Questions.CreateQuestion "Choose" (replicate 13 "option")] $ \invalid->do
            result<-timeout 3000000 (Questions.requestQuestion questionService invalid)
            check "direct question service rejects invalid arguments without owner admission"
              (case result of Just (Left _)->True; _->False)
          -- This owner has received no work: its first wake belongs to this
          -- queued request. Cancellation precedes the owner's first admission.
          withAsync (Tool.callTool tools service "ask_user" (object ["question" .= ("Cancelled before admission"::T.Text)])) $ \request->do
            timeout 3000000 (STM.atomically (Permissions.awaitPermissionWork permissions)) >>= maybe (error "Question did not reach its owner") pure
            cancel request
            refused<-Permissions.tickPermissions permissions savedDraft
            check "cancelled ingress creates neither review nor question" (dialog refused==Nothing && chatQuestion refused==Nothing)
          call savedDraft (object ["question" .= ("Cancelled before approval"::T.Text)]) $ \review request->do
            cancel request
            refused<-approve review
            check "cancelled public question cannot be resurrected by approval" (chatQuestion refused==Nothing)
          call savedDraft (object ["question" .= ("One permission per question"::T.Text)]) $ \review request->do
            check "question creation retains ordinary permission approval" (dialog review/=Nothing && chatQuestion review==Nothing)
            admitted<-approve review
            ident<-questionId (wait request)
            call admitted (object ["questionId" .= ident]) $ \unchanged pending->do
              result<-wait pending
              check "owned pending retrieval does not create another human approval"
                (dialog unchanged==Nothing && chatQuestion unchanged==chatQuestion admitted && case result of Right value->field "status" value==Just ("pending"::T.Text); _->False)
            writeFile path "[editor.mcp.permissions]\nask_user = 'disable'\n"
            call admitted (object ["questionId" .= ident]) $ \_ disabled->
              check "Disable still refuses owned question retrieval" . isLeft =<< wait disabled
            _<-send runtime "cancel" [] admitted
            pure ()
          writeFile path ""
          call savedDraft (object ["question" .= ("Revoked caller"::T.Text)]) $ \review request->do
            _<-AH.endAgent (AR.agentHub (conversationAgents runtime)) AH.Human primary
            refused<-approve review
            result<-wait request
            check "deferred approval cannot resurrect an ended question requester" (chatQuestion refused==Nothing && isLeft result)
          pure service
        closedReply<-timeout 3000000 (Tool.callTool tools retired "ask_user" (object ["question" .= ("After close"::T.Text)]))
        check "closed permission owner rejects retained question services" (case closedReply of
          Just (Left reason)->"closed" `T.isInfixOf` reason
          _->False)
    (closedRuntime,closedId)<-C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime->do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      (_,reply)<-questionTool runtime savedDraft (object ["question" .= ("Session closes"::T.Text)])
      ident<-questionId reply
      pure (runtime,ident)
    check "session shutdown refuses further question retrieval" . isLeft =<< questionPoll closedRuntime draftBase closedId
    BS.writeFile server (TE.encodeUtf8 (T.pack providerScript))
    BS.writeFile source "disk original\n"
    BS.writeFile secondSource "second original\n"
    (secondFile,secondBuffer)<-loadFile secondSource >>= either error pure
    (file,b)<-loadFile source >>= either error pure
    let desktop=insertText "unsaved " (addDocument (Just file) b (addDocument (Just secondFile) secondBuffer (initialDesktop (90,28))) {sideTree=Just (emptySidebar root 20 False)})
    forM_ [24,48] $ \columns -> forM_
      ["```sh\necho first\n\n\necho second\n```",
       "| Long heading | Other |\n|---|---|\n| A long wrapped value with 界 | Another wrapped value |"] $ \sourceText ->
      C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
        configured<-configure runtime ("yes"::T.Text) (initialDesktop (columns,1005))
        completed<-prompt runtime ("paging\n"<>TE.decodeUtf8 (BL.toStrict (encode (sourceText::T.Text)))) configured >>= done runtime
        -- Each fresh session receives exactly one incoming response to its only
        -- prompt. Its adopted incoming span identifies this fixture operation.
        shown<-await runtime "paging response adopted" (\d->any (\(_,_,_,outgoing)->not outgoing)
          (Vec.toList (W.preparedWindowMessages (targetBody "" d)))) completed
        let large=modifyActive (\w->w {bounds=Rect 0 1 columns 1000}) shown
        complete<-bodyEdge runtime "" False large
        let text=W.preparedWindowText (targetBody "" complete)
            expected=case bodyViewportFor complete "" of
              Just viewport->[contentLineAt text row | row<-[0..Vec.length (viewportRows viewport)-1]]
              Nothing->error "Missing complete paging body"
            small=modifyActive (\w->w {bounds=Rect 0 1 columns 5}) complete {screenSize=(columns,18)}
            previous=conversationBodySnapshot "" complete
            retained d=conversationViews d M.! ""
            ready d=conversationRowShift (retained d)==0 && conversationCaretIntent (retained d)==Nothing
            topLines d=case (bodyViewportFor d "",activeWindow d >>= windowPluginText d) of
              (Just viewport,Just body)->[contentLineAt (W.preparedWindowText body) row |
                row<-[viewportScroll viewport..min (Vec.length (viewportRows viewport)-1) (viewportScroll viewport+1)]]
              _->[]
            page forward extend d=await runtime "decorated transcript page" ready
              (fst (runCommand (if forward then CursorPageDown extend else CursorPageUp extend) d))
            assertPage index d=check "paging retains every physical code/table row in both directions"
              (topLines d==take 2 (drop index expected))
        first<-await runtime "two-row paging body" (\d->ready d && conversationBodySnapshot "" d/=previous) small
        assertPage 0 first
        lastPage<-foldM (\d index->do next<-page True False d; assertPage index next; pure next) first [1..length expected-1]
        original<-foldM (\d index->do next<-page False False d; assertPage index next; pure next) lastPage [length expected-2,length expected-3..0]
        let cancelled=fst (runCommand (CursorPageUp False) (fst (runCommand (CursorPageDown False) original)))
        settled<-await runtime "cancelled decorated page" ready cancelled
        assertPage 0 settled
        selected<-foldM (\d _->page True True d) original [1..3::Int]
        let selectedRange=conversationReplySelection (retained selected)
            resized=modifyActive (\w->w {bounds=(bounds w) {width=72}}) selected {screenSize=(72,18)}
        reflowed<-await runtime "decorated page reflow" (bodyAtWidth "") resized
        stable<-tickConversation runtime reflowed
        check "reflow retains logical selection and a stable physical viewport"
            (conversationReplySelection (retained reflowed)==selectedRange &&
             conversationAnchor (retained stable)==conversationAnchor (retained reflowed) &&
             maybe False (\viewport->viewportScroll viewport<Vec.length (viewportRows viewport)) (bodyViewportFor stable ""))
    -- Each guarded peer owns its request log and source. Its protocol responses
    -- identify admission; HUD text and another scenario's replies are irrelevant.
    forM_ [Warden.WardenObserve,Warden.WardenEnforce] $ \mode->do
      let nativeRoot=root </> (if mode==Warden.WardenObserve then "warden-observe" else "warden-enforce")
          nativeSource=nativeRoot </> "Source.hs"
          nativeLog=nativeRoot </> "messages.jsonl"
          config=Warden.defaultWardenSettings {Warden.wardenMode=mode}
          unavailable=SystemOne.SystemOneServices (pure Nothing) (\_ _ _->error "Unselected Warden supplier invoked")
          nativeEnvironment=object ["THC_LOG" .= nativeLog,"THC_SOURCE" .= nativeSource,"THC_SECOND" .= nativeSource,"THC_RESUME" .= ("yes"::T.Text)]
          nativeResponse ident=findResponse ident <$> readMessages nativeLog
      createDirectory nativeRoot
      BS.writeFile nativeSource "Warden source\n"
      (nativeFile,nativeBuffer)<-loadFile nativeSource >>= either error pure
      let nativeDesktop=insertText "unsaved " (addDocument (Just nativeFile) nativeBuffer (initialDesktop (90,28)))
            {defaultDirectory=Just nativeRoot,sideTree=Just (emptySidebar nativeRoot 20 False)}
      WardenRuntime.withWarden unavailable config (\_->pure (Right ["Preserve files unless their exact edit is approved."])) $ \warden->
        C.withConsoles $ \consoles->
          withGuardedConversationAt (Just warden) (WardenRuntime.wardenProviderFactory warden <$> ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin)
            (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles nativeRoot $ \runtime->do
              configured<-send runtime "configure" ["0","python3",json [server],json nativeEnvironment] nativeDesktop
              missingAdvice<-captureConversationAdvice runtime configured
              check "reviewed advice requires a focused real conversation input" (isLeft missingAdvice)
              shown<-send runtime "show" [] configured
              emptyAdvice<-captureConversationAdvice runtime shown
              check "empty primary input captures the advice owner without loading a supplier" (not (isLeft emptyAdvice))
              let existingDraft=draftAt (newBuffer "keep this human draft") (Selection 4 4) shown
              nonemptyAdvice<-captureConversationAdvice runtime existingDraft
              check "reviewed advice refuses an existing human draft"
                (case nonemptyAdvice of Left reason->"empty" `T.isInfixOf` reason; _->False)
              started<-prompt runtime "write" existingDraft
              if mode==Warden.WardenEnforce then do
                settled<-done runtime started
                readReply<-nativeResponse "read-1"
                writeReply<-nativeResponse "write-1"
                check "enforced native read and write without judgment return their exact errors"
                  (maybe False hasError readReply && maybe False hasError writeReply && dialog settled==Nothing)
                when terminalAvailable $ do
                  _<-prompt runtime "terminal-reject" settled >>= done runtime
                  terminalReply<-nativeResponse "terminal-create-1"
                  check "enforced native terminal creation is held before human approval or launch" (maybe False hasError terminalReply)
                  check "held native terminal never executes" . not =<< doesFileExist (nativeRoot </> "should-not-exist")
              else do
                approval<-modal runtime started
                readReply<-nativeResponse "read-1"
                check "observe retains the ordinary captured source read"
                  ((readReply >>= field "result" >>= field "content")==Just ("unsaved Warden source\n"::T.Text))
                observations<-WardenRuntime.wardenObservations (WardenRuntime.wardenAgent warden (AR.primaryAgent (conversationAgents runtime)))
                check "native observation records the delivered read, not the still-pending write"
                  ([(WardenRuntime.observationAction item,WardenRuntime.observationOutcome item) | item<-observations]
                    ==[("fs/read_text_file",WardenRuntime.WardenReturned)])
                _<-WardenRuntime.setWardenSettings warden config {Warden.wardenMode=Warden.WardenEnforce} >>= either (error . T.unpack) pure
                _<-actDialog runtime 0 approval >>= done runtime
                writeReply<-nativeResponse "write-1"
                check "switching Observe to Enforce requires a fresh judgment before retained native Write approval" (maybe False hasError writeReply)
              check "held or expired native writes preserve disk" . (=="Warden source\n") =<< BS.readFile nativeSource
    -- Actual failed native reads, followed by reviewed composer adoption and
    -- an ordinary human Steer. Each operation has its own protocol receipt.
    let adviceRoot=root </> "warden-advice"
        adviceSource=adviceRoot </> "Source.hs"
        adviceLog=adviceRoot </> "messages.jsonl"
        adviceEnvironment=object ["THC_LOG" .= adviceLog,"THC_SOURCE" .= adviceSource,"THC_RESUME" .= ("yes"::T.Text)]
        adviceConfig=Warden.defaultWardenSettings {Warden.wardenMode=Warden.WardenObserve}
        model=SystemOne.ReportedModel "review-check"
        decisionProvider=SystemOne.DecisionProvider (SystemOne.SupplierDescription "Review check" SystemOne.InProcess model Nothing 0) $ \_ use->
          use (SystemOne.DecisionDriver $ \input _->pure (Right (SystemOne.DecisionOutput model
            [SystemOne.DecisionAnswer (SystemOne.questionName q) SystemOne.BinaryAnswer
              (if SystemOne.questionName q=="repeated-failure" then [0.01,0.99] else [0.99,0.01]) Nothing
              | q<-SystemOne.decisionQuestions input] Nothing)))
    createDirectory adviceRoot
    BS.writeFile adviceSource "binary\0source"
    SystemOneOwner.withSystemOne $ \decisions->
      WardenRuntime.withWarden (SystemOneOwner.systemOneServices decisions) adviceConfig (\_->pure (Right [])) $ \warden->
        C.withConsoles $ \consoles->withGuardedConversationAt (Just warden)
          (WardenRuntime.wardenProviderFactory warden <$> ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin)
          (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles adviceRoot $ \runtime->do
            configured<-send runtime "configure" ["0","python3",json [server],json adviceEnvironment]
              ((initialDesktop (90,28)) {defaultDirectory=Just adviceRoot})
            shown<-send runtime "show" [] configured
            started<-submit runtime QuerySubmit (draftAt (newBuffer "warden-review") (Selection 13 13) shown)
            let ready pendingDesktop=do
                  next<-tickConversation runtime pendingDesktop
                  rows<-WardenRuntime.wardenObservations (WardenRuntime.wardenAgent warden (AR.primaryAgent (conversationAgents runtime)))
                  replies<-readMessages adviceLog
                  let arrived ident=case findResponse ident replies of Just _->True; Nothing->False
                  if length rows==2 && all arrived ["advice-1","advice-2"] && bufferLength (composerBuffer next)==0
                    then pure (next,replies) else threadDelay 1000 >> ready next
            (current,messages)<-timeout 8000000 (ready started) >>= maybe (error "Warden failed-read receipts did not arrive") pure
            check "both failed reads have actual error responses"
              (all (maybe False hasError . (`findResponse` messages)) ["advice-1","advice-2"])
            _<-SystemOneOwner.selectDecisionProvider decisions (Just decisionProvider) >>= either (error . show) pure
            (target,binding)<-captureConversationAdvice runtime current >>= either (error . T.unpack) pure
            advice<-WardenRuntime.prepareWardenAdvice binding >>= either (error . T.unpack) pure
            let text=WardenRuntime.wardenAdviceText advice
                prepared=newBuffer text
                newer=draftAt (newBuffer "my newer draft") (Selection 14 14) current
            unchanged<-adoptConversationAdvice runtime target advice prepared newer
            check "late review cannot overwrite a new human draft" (contents (composerBuffer unchanged)=="my newer draft")
            adopted<-adoptConversationAdvice runtime target advice prepared current
            check "review places advice in the existing composer" (contents (composerBuffer adopted)==text)
            beforeSend<-readMessages adviceLog
            let isSteer entry=field "method" entry==Just ("_session/steering"::T.Text)
            check "preparing and adopting advice sends no steering" (not (any isSteer beforeSend))
            _<-submit runtime SteerSubmit adopted >>= done runtime
            sent<-readMessages adviceLog
            check "ordinary human Steer sends the reviewed draft"
              (any (\entry->isSteer entry && case field "params" entry >>= field "prompt" of
                Just [value]->field "text" value==Just text;_->False) sent)
    -- Provider acquisition completes independently of UI ticks. Holding adoption
    -- gives Cancel a deterministic completed-but-unowned client to retire.
    forM_ [False,True] $ \cancelled->C.withConsoles $ \consoles->withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime->do
      configured<-configure runtime ("yes"::T.Text) desktop
      before<-length <$> logged
      started<-send runtime "new" [] configured
      let waitInitialize=do
            entries<-drop before <$> logged
            case [pid | entry<-entries,field "method" entry==Just ("initialize"::T.Text),Just pid<-[field "fixtureProcessId" entry::Maybe Int]] of
              pid:_->pure pid
              _->threadDelay 1000 >> waitInitialize
      originalProcess<-timeout 8000000 waitInitialize >>= maybe (error "ACP startup did not send initialize independently of the UI") pure
      pendingReply<-agentSettingsReply runtime started
      pendingSettings<-pendingReply >>= either (error . T.unpack) pure
      check "ACP client acquisition waits for UI adoption without running on the UI thread"
        (field "connected" pendingSettings==Just False && field "replying" pendingSettings==Just True)
      ready<-if cancelled then send runtime "cancel" [] started >>= done runtime else done runtime started
      readyReply<-agentSettingsReply runtime ready
      readySettings<-readyReply >>= either (error . T.unpack) pure
      check "Cancel prevents adoption of a completed startup client"
        (field "connected" readySettings==Just (not cancelled))
      _<-prompt runtime "stream" ready >>= done runtime
      entries<-drop before <$> logged
      let count method=length (filter ((==Just (method::T.Text)).field "method") entries)
          promptProcesses=[pid | entry<-entries,field "method" entry==Just ("session/prompt"::T.Text),Just pid<-[field "fixtureProcessId" entry::Maybe Int]]
          ownsNew pid=length [() | entry<-entries,field "method" entry==Just ("session/new"::T.Text),field "fixtureProcessId" entry==Just pid]==1
      -- Negotiation can finish before cancellation without UI adoption. Observe
      -- the actual replacement prompt owner, not discarded session/new history.
      check "replacement startup never reuses the cancelled provider"
        (count "initialize"==(if cancelled then 2 else 1) && count "session/prompt"==1 && case promptProcesses of
          [pid]->ownsNew pid && (if cancelled then pid/=originalProcess else pid==originalProcess)
          _->False)
    -- Services belong to the editor session, not its mounted ACP provider.
    -- Use the same real peer/approval route as the terminal checks below.
    when (terminalAvailable && os/="mingw32") $ withSessionServices $ \services->do
      let consoles=sessionConsoles services
          jobs=sessionBuildJobs services
          base=(initialDesktop (90,28)) {defaultDirectory=Just root}
          serviceCore=sessionEffects services App.applyEffects
          awaitService label pump predicate current=timeout 8000000 (loop current) >>= maybe (error ("Session ownership: "++label)) pure
            where loop d=do
                    next<-pump d
                    ready<-predicate next
                    if ready then pure next else threadDelay 10000 >> loop next
      sharedJob<-Jobs.startBuildJob jobs "Session fixture" root
        [("python3",["-u","-c","import time; print('shared captured output',flush=True); time.sleep(30)"])] base
      (sharedId,sharedDesktop)<-C.startConsole consoles
        (Terminal.TerminalConfig "python3" ["-u","-c","import time; print('shared terminal output',flush=True); time.sleep(30)"] [] root 80 24)
        65536 sharedJob >>= either (error.T.unpack) pure
      warm<-awaitService "shared output" (tickSessionServices services) (\_->do
        (out,_)<-Jobs.buildJobStdout jobs
        terminal<-C.consoleOutput consoles sharedId
        pure ("shared captured output" `T.isInfixOf` out && either (const False) (\(bytes,_,_)->"shared terminal output" `BS.isInfixOf` bytes) terminal)) sharedDesktop
      before<-Jobs.buildJobStatus jobs warm
      jobId<-maybe (error "Missing shared job ID") pure (field "jobId" before :: Maybe T.Text)
      (providerId,retired)<-withConversationAt (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles root $ \runtime->do
        configured<-configure runtime ("yes"::T.Text) warm
        approval<-prompt runtime "terminal-hold" configured >>= modal runtime
        accepted<-actDialog runtime 0 approval
        let pump d=tickSessionServices services d >>= tickConversation runtime
        owned<-awaitService "approved ACP terminal" pump (\_->do
          entries<-C.listConsoles consoles
          pure (any (\(ident,_,_)->ident/=sharedId) entries)) accepted
        entries<-C.listConsoles consoles
        providerId<-case [ident | (ident,_,_)<-entries,ident/=sharedId] of
          [ident]->pure ident
          _->error "Expected one ACP-owned terminal"
        pure (providerId,owned)
      entries<-C.listConsoles consoles
      after<-Jobs.buildJobStatus jobs retired
      check "provider retirement releases only its own terminal and preserves shared job"
        (all (\(ident,_,_)->ident/=providerId) entries && any (\(ident,_,code)->ident==sharedId && code==Nothing) entries &&
         field "jobId" after==Just jobId && field "active" after==Just True)
      let closeView d ident=fst (runCommand Close (focusWindow ident d))
          outputWindows=[windowId w | w<-windows retired,case windowContent w of PluginContent{}->True; _->False]
          terminalWindows=[windowId w | w<-windows retired,Just doc<-[windowDocument (buffers retired) w],documentLabel doc==Just ("Terminal "<>sharedId)]
          closed=foldl closeView retired (outputWindows++terminalWindows)
      stayedClosed<-tickSessionServices services closed
      output<-Jobs.buildJobStdout jobs
      terminal<-C.consoleOutput consoles sharedId
      check "closed shared views retain exact output without reopening"
        (all (`notElem` map windowId (windows stayedClosed)) (outputWindows++terminalWindows) &&
         "shared captured output" `T.isInfixOf` fst output && either (const False) (\(bytes,_,_)->"shared terminal output" `BS.isInfixOf` bytes) terminal)
      stopping<-stopSessionBuild services stayedClosed
      stopped<-awaitService "shared job Stop" (tickSessionServices services)
        (\d->(==Just False) . field "active" <$> Jobs.buildJobStatus jobs d) stopping
      let compiler=root </> "session-compiler"
      writeFile compiler "#!/bin/sh\nprintf 'build without conversation\\n'\n"
      permissions<-getPermissions compiler
      setPermissions compiler permissions {executable=True}
      _<-persist (sessionDirectory services </> "run.json")
        (Build.buildConfigValue root (Build.BuildConfig THC compiler "" "" "" [])) >>= either (error.T.unpack) pure
      queued<-snd <$> serviceCore stopped [ServiceAction "make" []]
      completed<-awaitService "build without Conversation" (\d->tickSessionServices services d >>= tickBuildPreparation services serviceCore)
        (\d->do facts<-Jobs.buildJobStatus jobs d; (text,_)<-Jobs.buildJobStdout jobs
                pure (field "jobId" facts/=Just jobId && field "active" facts==Just False && "build without conversation" `T.isInfixOf` text)) queued
      check "session build runs after provider retirement" (dialog completed==Nothing)
      _<-C.releaseConsole consoles sharedId
      removeFile (sessionDirectory services </> "run.json")
      pure ()
    -- A submitted answer resumes the original idle provider through its existing
    -- query owner. A replacement with the same provider session ID cannot replay it.
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      configured<-configure runtime ("yes"::T.Text) desktop
      connected<-prompt runtime "stream" configured >>= done runtime
      let liveDraft=draftAt (newBuffer "newer independent draft") (Selection 6 6) connected
      (asked,creation)<-questionTool runtime liveDraft (object ["question" .= ("Resume the idle provider?"::T.Text),"choices" .= (["async-answer-resume-marker"]::[T.Text])])
      ident<-questionId creation
      submitted<-clickAction runtime "question-submit" =<< clickAction runtime "question-choice" asked
      resumed<-done runtime submitted
      messages<-logged
      let answerPrompts=[params | entry<-messages,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value],"async-answer-resume-marker" `T.isInfixOf` json params]
      check "explicit answer wakes the original idle provider once with question attribution"
        (length answerPrompts==1 && all (T.isInfixOf ("question "<>T.pack (show ident)).json) answerPrompts && contents (composerBuffer resumed)=="newer independent draft")
      result<-questionPoll runtime resumed ident
      check "delivered answer stays available without another transcript record"
        (case result of Right value->field "answer" value==Just ("async-answer-resume-marker"::T.Text) && T.count "Resume the idle provider?" (conversationText resumed)==1; _->False)
      (held,reply)<-questionTool runtime resumed (object ["question" .= ("Do not replay"::T.Text),"choices" .= (["async-retired-answer-marker"]::[T.Text])])
      oldId<-questionId reply
      originalCaller<-captureQuestionCaller runtime (AR.primaryAgent (conversationAgents runtime)) >>= either (error . T.unpack) pure
      queued<-clickActionBeforeTick runtime False "question-submit" =<< clickAction runtime "question-choice" held
      -- This law supplies replacement before queued-answer admission. Ordinary
      -- New menu tests above retain their worker path and fresh idle checks.
      target<-captureConversationSession runtime queued >>= either (error . T.unpack) pure
      replacement<-snd <$> conversationEffects runtime fallback queued
        [ConversationSessionAction (Session.NewConversation (Session.conversationReceipt target))] >>= done runtime
      (_,oldCreation)<-questionReply runtime (Just originalCaller) replacement (object ["question" .= ("Old queued request"::T.Text)])
      check "old queued admission cannot bind to a replacement provider" . isLeft =<< oldCreation
      stale<-questionPoll runtime replacement oldId
      check "same session label on a new connection cannot retrieve an old answer"
        (case stale of Left reason->"expired" `T.isInfixOf` reason; _->False)
      let settled=replacement
      entries<-logged
      check "retired queued answer never prompts the replacement provider"
        (not (any (T.isInfixOf "async-retired-answer-marker".json) entries) && agentQueued settled==0)
      (pending,_)<-questionTool runtime settled (object ["question" .= ("Pending lifetime"::T.Text)])
      retired<-send runtime "new" [] pending >>= connectionState runtime True "pending owner retirement"
      check "provider retirement removes an unanswered question without creating an answer" (chatQuestion retired==Nothing)
#ifndef mingw32_HOST_OS
    -- Hold an actual filesystem read open while the provider sends more work.
    -- The desktop must keep ticking, and a later write cannot bless user edits
    -- made while its request was waiting behind that read.
    let pipe=root </> "slow-source"
    createNamedPipe pipe 0o600
    withHeldRead server pipe "held read\n" $ \opened release writer -> C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
        configured<-configure runtime ("yes"::T.Text) desktop
        started<-prompt runtime "slow-files" configured
        responsive<-await runtime "provider update behind held file read"
          (T.isInfixOf "file requests sent" . conversationText) started
        waitForReader opened
        let edited=insertText "during read " (focusSource responsive)
        composing<-send runtime "show" [] edited
        let typed=fst (handleEvent (V.EvPaste "draft stays responsive") (setComposerInput (composerBuffer composing) (composerSelection composing) True composing))
        ticked<-timeout 1000000 (tickConversation runtime typed)
        progressed<-maybe (error "Desktop tick blocked on ACP file read") pure ticked
        check "desktop input progresses while ACP filesystem read is held"
          (contents (composerBuffer progressed)=="draft stays responsive" && "during read " `T.isInfixOf` contents (documentBuffer (sourceDocument progressed)))
        check "file results are not delivered out of request order" . (==Nothing) =<< response "slow-write"
        check "held read has not been released" =<< isEmptyMVar release
        putMVar release WriteHeldPayload
        wait writer
        completed<-done runtime progressed
        readResult<-response "slow-read"
        writeResult<-response "slow-write"
        check "held read replies after release" ((readResult >>= field "result" >>= field "content")==Just ("held read\n"::T.Text))
        check "captured write rejects intervening buffer edits without approval"
          (maybe False hasError writeResult && dialog completed==Nothing)
        check "stale asynchronous write leaves disk intact" . (=="disk original\n") =<< BS.readFile source
    forM_ ["slow-replaced","slow-private"] $ \scenario -> do
      withHeldRead server pipe "held read\n" $ \held releaseCapture writer -> C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
          configured<-configure runtime ("yes"::T.Text) desktop
          started<-prompt runtime scenario configured
          waiting<-await runtime "prepared read behind FIFO head" (T.isInfixOf "guarded requests sent" . conversationText) started
          waitForReader held
          let guarded=if scenario=="slow-private" then waiting {guestPrivatePaths=source:guestPrivatePaths waiting}
                else waiting {buffers=M.map (\doc->if fmap filePath (documentFile doc)==Just source
                  then doc {documentBuffer=(newBuffer "same revision replacement") {revision=revision (documentBuffer doc)}} else doc) (buffers waiting)}
          check "prepared response stays queued until FIFO head completes" . (==Nothing) =<< response (scenario<>"-source")
          putMVar releaseCapture WriteHeldPayload
          wait writer
          completed<-done runtime guarded
          answer<-response (scenario<>"-source")
          check "prepared reads reject equal-revision replacement or newly private source"
            (maybe False hasError answer && dialog completed==Nothing)
    cancelOpened<-newEmptyMVar
    cancelRelease<-newEmptyMVar
    withAsync (bracket (Posix.openFd pipe Posix.ReadWrite Posix.defaultFileFlags >>= \fd -> Posix.setFdOption fd Posix.CloseOnExec True >> Posix.fdToHandle fd) hClose $ \_ -> do
      putMVar cancelOpened ()
      takeMVar cancelRelease) $ \writer -> do
        closed<-timeout 3000000 $ C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
          takeMVar cancelOpened
          configured<-configure runtime ("yes"::T.Text) desktop
          started<-prompt runtime "slow-cancel" configured
          ready<-await runtime "held cancellation request" (T.isInfixOf "cancel file sent" . conversationText) started
          result<-timeout 1000000 (send runtime "cancel" [] ready)
          cancelled<-maybe (error "Cancellation joined blocked ACP read") pure result
          settledCancellation<-done runtime cancelled
          answer<-timeout 1000000 $ let loop=do value<-response "cancel-read"; maybe (threadDelay 1000 >> loop) pure value in loop
          check "cancellation responds to outstanding capture without approval" (maybe False hasError answer)
          shutdown<-prompt runtime "slow-shutdown" settledCancellation
          _<-await runtime "held shutdown request" (T.isInfixOf "shutdown file sent" . conversationText) shutdown
          pure ()
        check "conversation shutdown owns and stops cancelled file workers" (closed==Just ())
        putMVar cancelRelease ()
        wait writer
    let runSettings=settings </> "run.json"
    createNamedPipe runSettings 0o600
    withHeldRead server runSettings "{\"toolchain\":\"GHC\"}" $ \opened release writer -> withSessionServices $ \runtime -> do
        ready<-timeout 1000000 (tickSessionServices runtime desktop)
        responsive<-maybe (error "Idle tick blocked on build settings read") pure ready
        -- The child acknowledges an actual reader, never just its own writer.
        -- Keep polling if discovery reached the FIFO before the child opened it.
        let reader current=do
              next<-tickSessionServices runtime current
              pending<-isEmptyMVar opened
              if pending then threadDelay 10000 >> reader next else pure next
        held<-timeout 3000000 (reader responsive) >>= maybe (error "Settings reader did not acquire held FIFO") pure
        waitForReader opened
        repeatedTick<-timeout 1000000 (tickSessionServices runtime held)
        check "repeated ticks do not join or duplicate blocked settings discovery" (maybe False (const True) repeatedTick)
        putMVar release WriteHeldPayload
        wait writer
        let loop current=do
              next<-tickSessionServices runtime current
              if toolchain next==Just GHC then pure next else threadDelay 10000 >> loop next
        _<-timeout 8000000 (loop held) >>= maybe (error "asynchronous persisted toolchain timed out") pure
        pure ()
    removeFile runSettings
    -- Context reads happen before enqueueing a prompt. Holding one must leave
    -- the draft editable; human and Hub cancellation must retire unsent work.
    forM_ [False,True] $ \hubOrigin -> C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      configured<-configure runtime ("yes"::T.Text) desktop
      connected<-prompt runtime "stream" configured >>= done runtime
      let contextPath=root </> "thc.toml"
      createNamedPipe contextPath 0o600
      contextOpened<-newEmptyMVar
      contextRelease<-newEmptyMVar
      withAsync (bracket (Posix.openFd contextPath Posix.ReadWrite Posix.defaultFileFlags >>= \fd -> Posix.setFdOption fd Posix.CloseOnExec True >> Posix.fdToHandle fd) hClose $ \handle -> do
        putMVar contextOpened ()
        takeMVar contextRelease
        BS.hPut handle "[editor.agent]\ncontext = 'late guidance'\n") $ \writer -> do
          takeMVar contextOpened
          let agents=conversationAgents runtime
              hub=AR.agentHub agents
              primary=AR.primaryAgent agents
              draft=draftBuffer (newBuffer "cancel before send") connected
          (ticket,preparing)<-if hubOrigin then do
            number<-AH.sendAgent hub AH.Human primary "cancel before send" >>= either (error . T.unpack) pure
            admitted<-await runtime "Hub delivery context preparation" agentReplying draft
            check "Hub preparation retains its admitted receipt" =<< AR.primaryDeliveryActive agents
            pure (Just number,admitted)
          else do
            fast<-timeout 1000000 (submit runtime QuerySubmit draft)
            prepared<-maybe (error "Context preparation blocked send/input") pure fast
            pure (Nothing,prepared)
          check "draft remains while context is preparing" (contents (composerBuffer preparing)=="cancel before send")
          next<-timeout 1000000 (tickConversation runtime preparing)
          responsive<-maybe (error "Context preparation blocked tick") pure next
          let edited=draftBuffer (newBuffer "newer human draft") responsive
          cancelled<-if hubOrigin then do
            _<-AH.cancelAgent hub AH.Human primary >>= either (error . T.unpack) pure
            fast<-timeout 1000000 (tickConversation runtime edited)
            maybe (error "Hub preparation cancellation blocked tick") pure fast
          else send runtime "cancel" [] edited
          check "cancelling context preparation preserves newer draft" (contents (composerBuffer cancelled)=="newer human draft")
          forM_ ticket $ \number->do
            active<-AR.primaryDeliveryActive agents
            check "cancelled unsent Hub prompt releases admitted receipt" (not active)
            result<-AH.waitAgent hub AH.Human primary number 2000 >>= either (error . T.unpack) pure
            check "cancelled unsent Hub prompt has a terminal result" (field "status" result==Just ("cancelled"::T.Text))
          putMVar contextRelease ()
          wait writer
          removeFile contextPath
          settled<-foldM (\state _ -> threadDelay 1000 >> tickConversation runtime state) cancelled [1..20::Int]
          entries<-logged
          check "cancelled context result never sends a prompt"
            (not (any (T.isInfixOf "cancel before send" . json) entries) && contents (composerBuffer settled)=="newer human draft")
#endif
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      configured<-configure runtime ("yes"::T.Text) desktop
      check "configuration saved to isolated XDG directory" =<< doesFileExist (settings </> "agents.json")
      streamed<-prompt runtime "stream" configured >>= done runtime >>= await runtime "adopted streamed body" (\d->"[completed] Local tool" `T.isInfixOf` conversationText d && "Hello" `T.isInfixOf` conversationText d)
      entries<-logged
      let initParams=[params | entry<-entries,field "method" entry==Just ("initialize"::T.Text),Just params<-[field "params" entry]]
      check "initialize advertises actual terminal capability" (case initParams of p:_ -> (field "clientCapabilities" p >>= field "terminal")==Just terminalAvailable; [] -> False)
      check "context footer uses latest provider usage and capacity"
        (agentContextUsage streamed==Just (148000,400000) && "37% · 148k/400k" `T.isInfixOf` snapshot streamed)
      check "new session handshake" (any ((==Just ("session/new"::T.Text)).field "method") entries)
      check "conversation has an inline composer" ("Shift+Enter Newline" `T.isInfixOf` snapshot streamed)
      check "conversation renders streamed Markdown" ("Hello" `T.isInfixOf` conversationText streamed && not ("**bold" `T.isInfixOf` conversationText streamed))
      check "conversation omits speaker headings and session banner once chatting"
        (not (any (`elem` T.lines (conversationText streamed)) ["You","Agent"]) && not ("Session:" `T.isInfixOf` conversationText streamed))
      check "conversation preserves Markdown styling" (any ((==BubbleText 1 False (BoldStyle Keyword)).snd) (conversationHighlight streamed))
      check "tool update merges pending record" (T.count "[completed] Local tool" (conversationText streamed)==1 && not ("[pending] Local tool" `T.isInfixOf` conversationText streamed))
      check "tool activity starts collapsed without raw arguments" (not ("rawInput" `T.isInfixOf` conversationText streamed) && "▸" `T.isInfixOf` conversationText streamed)
      firstPage<-bodyEdge runtime "" False streamed
      let twoRows=modifyActive (\w->w {bounds=(bounds w) {height=5}}) firstPage
          page forward d=await runtime "page across transcript separator" pageReady
            (fst (runCommand (if forward then CursorPageDown False else CursorPageUp False) d))
          pageReady d=case M.lookup "" (conversationViews d) of
            Just view->conversationRowShift view==0 && conversationCaretIntent view==Nothing
            _->False
          topRow d=do
            viewport<-bodyViewportFor d ""
            bodyRowPoint <$> (viewportRows viewport Vec.!? viewportScroll viewport)
      check "two-row transcript paging fixture"
        (maybe False ((==2).pluginBodyRows twoRows) (activeWindow twoRows))
      separatorPage<-page True twoRows
      let anchor d=conversationAnchor <$> M.lookup "" (conversationViews d)
          pagingCheckpoint=root </> "paging-checkpoint.json"
      writeCheckpoint pagingCheckpoint separatorPage >>= either (error.T.unpack) pure
      restoredPage<-readCheckpoint pagingCheckpoint desktop >>= either (error.T.unpack) pure
      check "checkpoint retains a transcript separator anchor" (anchor restoredPage==anchor separatorPage)
      nextPage<-page True separatorPage
      previousPage<-page False nextPage
      originalPage<-page False previousPage
      check "paging traverses the same transcript separator in both directions"
        (topRow separatorPage==Just Nothing && topRow previousPage==Just Nothing &&
          case (topRow twoRows,topRow nextPage,topRow originalPage) of
            (Just (Just first),Just (Just next),Just (Just original))->first/=next && first==original
            _->False)
      let roundTrip=fst (runCommand (CursorPageUp False) (fst (runCommand (CursorPageDown False) originalPage)))
      unchangedPage<-await runtime "opposite page requests before presentation" pageReady roundTrip
      check "opposite pending page requests settle on the original viewport"
        (topRow unchangedPage==topRow originalPage)
      let selectedChat=draftAt (newBuffer "retained draft") (Selection 2 2) streamed
          selectedWindow=fromMaybe (error "missing live copy frame") (activeWindow selectedChat)
          selectedBody=targetBody "" selectedChat
          liveContent=W.preparedWindowText selectedBody
          interval ident=case [(a,z) | (a,z,messageId,_)<-Vec.toList (W.preparedWindowMessages selectedBody),messageId==ident] of
            first:_->first
            _->error "missing live copy bubble"
          (from,_)=interval 0
          (_,to)=interval 1
          click pos state=let (row,col)=windowTextPosition selectedChat selectedWindow liveContent pos
            in fst (handleEvent (V.EvMouseDown (left (bounds selectedWindow)+1+col) (top (bounds selectedWindow)+1+row) V.BLeft []) state)
          dragged=fst (handleEvent (V.EvMouseUp 0 0 (Just V.BLeft)) (click to (click from selectedChat)))
          (copying,copyRequests)=handleEvent (V.EvKey (V.KChar 'c') [V.MCtrl]) dragged
      (_,queuedCopy)<-textPresentationEffects presentation fallback copying copyRequests
      copiedChat<-await runtime "live transcript drag copy" ((=="User: stream\n\nBot: Hello").clipboard) queuedCopy
      retainedDraft<-sameDraftRoot selectedChat copiedChat
      check "live transcript Copy retains the cursor and exact draft while carrying canonical attribution"
        (composerFocused copiedChat && retainedDraft && composerSelection copiedChat==Selection 2 2 &&
         any (\effect->case effect of CopyConversation{}->True; _->False) copyRequests)
      let draftActions=[fst (handleEvent (V.EvKey V.KRight []) dragged),
            fst (handleEvent (V.EvKey V.KLeft [V.MShift]) dragged),fst (runCommand Undo dragged),fst (runCommand SelectAll dragged)]
      check "actual draft navigation, history and selection retire the transcript copy selection"
        (all (\current->maybe False ((==Nothing).conversationReplySelection) (M.lookup "" (conversationViews current))) draftActions)
      let activityAction=case [values | (_,_,name,values)<-conversationActions streamed,name=="toggle-activity"] of values:_->values; _->error "missing activity action"
      expanded<-clickAction runtime "toggle-activity" streamed
      check "expanded activity retains original request and response JSON" (all (`T.isInfixOf` conversationText expanded) ["rawInput","rawOutput","original argument","exact response"])
      let selectedActivity=modifyActive (\w->w {selection=Selection 0 (maybe 0 (contentLength.W.preparedWindowText) (conversationBodySnapshot "" expanded))}) expanded
          (preparingSelection,selectionEffects)=runCommand Copy selectedActivity
      (_,selectionRequested)<-textPresentationEffects presentation fallback preparingSelection selectionEffects
      selectionCopied<-await runtime "activity selection copy" (T.isInfixOf "Hello".clipboard) selectionRequested
      let selectedTextOnly=clipboard selectionCopied
      check "conversation copies omit activity chevrons and raw JSON" (not ("rawInput" `T.isInfixOf` selectedTextOnly) && not ("▾" `T.isInfixOf` selectedTextOnly) && "Hello" `T.isInfixOf` selectedTextOnly)
      collapsed<-send runtime "toggle-activity" activityAction expanded >>= await runtime "adopted expansion" (\d->conversationBodySnapshot "" d/=conversationBodySnapshot "" expanded)
      check "activity collapses without changing prose" (conversationText collapsed==conversationText streamed)
      grouped<-prompt runtime "tool-run" collapsed >>= done runtime >>= await runtime "adopted tool run" (T.isInfixOf "▸▸ 3 tool calls · 1 failed".conversationText)
      let groupActions d=[values | (_,_,name,values)<-conversationActions d,name=="toggle-tool-run"]
          singleActions d=[values | (_,_,name,values)<-conversationActions d,name=="toggle-activity"]
      check "consecutive calls collapse to one double chevron with visible failures"
        (length (groupActions grouped)==1 && "▸▸ 3 tool calls · 1 failed" `T.isInfixOf` conversationText grouped &&
         length (singleActions grouped)==2 && not ("run argument" `T.isInfixOf` conversationText grouped))
      openedGroup<-clickAction runtime "toggle-tool-run" grouped
      check "expanding a run reveals tightly stacked individual calls"
        (length (singleActions openedGroup)==5 && "▾▾ 3 tool calls" `T.isInfixOf` conversationText openedGroup &&
         "[completed] Read files\n  ▸ [completed] Run tests\n  ▸ [failed] Check output" `T.isInfixOf` conversationText openedGroup)
      let firstRunCall=case drop 1 (singleActions openedGroup) of values:_->values; _->error "missing grouped call"
          runAction d=case groupActions d of values:_->values; _->error "missing run toggle"
      detailGroup<-send runtime "toggle-activity" firstRunCall openedGroup >>= await runtime "adopted expansion" (\d->conversationBodySnapshot "" d/=conversationBodySnapshot "" openedGroup)
      check "group members still expose exact request and reply details"
        (all (`T.isInfixOf` conversationText detailGroup) ["run argument","run result"])
      foldedGroup<-send runtime "toggle-tool-run" (runAction detailGroup) detailGroup >>= await runtime "adopted expansion" (\d->conversationBodySnapshot "" d/=conversationBodySnapshot "" detailGroup)
      check "folding a run hides every member and its expanded JSON"
        (conversationText foldedGroup==conversationText grouped)
      reopenedGroup<-send runtime "toggle-tool-run" (runAction foldedGroup) foldedGroup >>= await runtime "adopted expansion" (\d->conversationBodySnapshot "" d/=conversationBodySnapshot "" foldedGroup)
      check "unfolding restores individual detail state"
        (conversationText reopenedGroup==conversationText detailGroup)
      check "provider settings appear in the title" (conversationTitle streamed=="fixture-model (high) ▼")
      effortChanged<-withChoiceMenus runtime reopenedGroup $ \tickChoices act mountedInitial->do
        let popupReference d=case contextKind d of FormChoicesContext reference _ _->Just reference; _->Nothing
            awaitChoice label predicate initial=timeout 5000000 (loop initial) >>= maybe (error ("Choice popup did not complete: "++label)) pure
              where loop d=do
                      next<-tickChoices d
                      ready<-predicate next
                      if ready then pure next else threadDelay 1000 >> loop next
            opened label=awaitChoice label (\d->pure (contextMenu d/=Nothing && popupReference d/=Nothing))
            submenu before=awaitChoice "opening values" (\d->pure (contextMenu d/=Nothing && popupReference d/=Nothing && popupReference d/=popupReference before))
            -- A provider ACK can update the title before the hub commits its
            -- new configuration receipt. Await that operation and its host
            -- retirement before starting another setting change.
            awaitConfiguration option value=awaitChoice ("configuration "++T.unpack option) $ \d->do
              let agents=conversationAgents runtime
                  hub=AR.agentHub agents
                  who=AR.primaryAgent agents
              current<-AH.agentConfiguration hub who
              pending<-AH.agentControlPending hub who
              pure (not pending && not (agentReplying d) && case current of
                Right (_,choices)->any (\choice->AH.configId choice==option && AH.configCurrent choice==value) choices
                _->False)
            select index d=act (handleEvent (V.EvKey V.KEnter []) d {contextMenu=fmap (\(rect,_)->(rect,index)) (contextMenu d)})
        mounted<-awaitChoice "waiting for the agent to become idle"
          (\d->pure (not (agentReplying d) && agentQueued d==0)) mountedInitial
        let conversationWindow=fromMaybe (error "conversation window") (activeWindow mounted)
            titleRect=agentTitleRect mounted conversationWindow
        titleMenu<-act (handleEvent (V.EvMouseDown (left titleRect) (top titleRect) V.BLeft []) mounted) >>= opened "opening model categories"
        check "title click opens the two-level popup without a modal or moving the window"
          (dialog titleMenu==Nothing && drag titleMenu==Nothing && length (contextItemsFor titleMenu)==2)
        modelMenu<-select 0 titleMenu >>= submenu titleMenu
        check "value popup preserves the provider checkmark and labels" ("✓ fixture-model" `T.isInfixOf` snapshot modelMenu && "fixture-other" `T.isInfixOf` snapshot modelMenu)
        let chosen=fst (handleEvent (V.EvKey V.KDown []) modelMenu)
            (changing,changeEffects)=handleEvent (V.EvKey V.KEnter []) chosen
        check "model selection captures the installed form before closing its popup"
          (conversationTitle changing==conversationTitle mounted && case changeEffects of [SubmitPopupChoiceForm _ _ 1 HideMenu.HumanMenu]->True; _->False)
        changed<-act (changing,changeEffects)
        updated<-awaitConfiguration "model" "fixture-other" changed
        check "model acknowledgement updates title and choices" (conversationTitle updated=="fixture-other (high) ▼")
        effortCategory<-act (runCommand AgentChoose updated) >>= opened "opening effort categories"
        effortMenu<-select 1 effortCategory >>= submenu effortCategory
        effortPending<-select 1 effortMenu
        effortChanged<-awaitConfiguration "reasoning_effort" "ultra" effortPending
        check "effort acknowledgement updates title" (conversationTitle effortChanged=="fixture-other (ultra) ▼")
        let primaryRuntime=conversationAgents runtime
        primaryHistory<-AH.historyAgent (AR.agentHub primaryRuntime) AH.Human (AR.primaryAgent primaryRuntime) 0 100
        check "primary model and effort use the captured hub configuration path" (case primaryHistory of
          Right history->length [() | event<-AH.historyEvents history,AH.historyKind event=="configured"]>=2
          _->False)
        pure effortChanged
      copyRequested<-send runtime "copy" [] effortChanged
      let copySerial=fst (clipboardExport copyRequested)
      copied<-await runtime "raw transcript copy receipt" (\d->case clipboardExport d of
        (serial,Just _)->serial==copySerial
        _->False) copyRequested
      check "copy retains raw Markdown" ("**bold text**" `T.isInfixOf` clipboard copied)
      savedSession<-awaitResumeRecord (settings </> "agent-session.json") "fixture-session"
      check "session ID persisted" ((savedSession >>= field "sessionId")==Just ("fixture-session"::T.Text))
      permission<-prompt runtime "permission" copied >>= modal runtime
      check "permission is not answered before user choice" . (==Nothing) =<< response "permission-1"
      reviewed<-actDialog runtime 1 permission >>= tickConversation runtime
      check "Review opens a read-only request without answering" (dialog reviewed==Nothing && maybe False ((==Just "Agent request").documentLabel) (activeDocument reviewed))
      check "reviewed permission remains unanswered" . (==Nothing) =<< response "permission-1"
      returned<-send runtime "show" [] reviewed >>= modal runtime
      let chooseAllow=returned {dialog=fmap (\dg -> dg {fields=map chooseAllowOption (fields dg)}) (dialog returned)}
      allowed<-actDialog runtime 0 chooseAllow >>= done runtime
      answer<-response "permission-1"
      check "explicit option ID returned" ((answer >>= field "result" >>= field "outcome" >>= field "optionId")==Just ("allow"::T.Text))
      deniedDialog<-prompt runtime "permission" allowed >>= modal runtime
      denied<-escape runtime deniedDialog >>= done runtime
      deniedAnswer<-response "permission-2"
      check "Escape cancels permission" ((deniedAnswer >>= field "result" >>= field "outcome" >>= field "outcome")==Just ("cancelled"::T.Text))
      proposed<-prompt runtime "write" (focusSource denied) >>= modal runtime
      readAnswer<-response "read-3"
      check "ACP read returns unsaved editor contents" ((readAnswer >>= field "result" >>= field "content")==Just ("unsaved disk original\n"::T.Text))
      check "agent write waits for approval" . (=="disk original\n") =<< BS.readFile source
      editReview<-actDialog runtime 1 proposed >>= tickConversation runtime
      check "write Review leaves disk unchanged" . (=="disk original\n") =<< BS.readFile source
      editReturned<-send runtime "show" [] editReview >>= modal runtime
      written<-actDialog runtime 0 editReturned >>= done runtime
      check "approved ACP write saves disk" . (=="agent saved\n") =<< BS.readFile source
      check "approved write uses ordinary Undo" (contents (undo (documentBuffer (sourceDocument written)))=="unsaved disk original\n")
      check "approved write marks buffer saved" (not (dirty (documentBuffer (sourceDocument written))))
      staleDialog<-prompt runtime "write" (focusSource written) >>= modal runtime
      let editedSource=insertText "later " (focusSource staleDialog)
      rejected<-actDialog runtime 0 editedSource
      stale<-done runtime rejected
      staleAnswer<-response "write-4"
      check "stale revision rejects agent write" (maybe False hasError staleAnswer && "later " `T.isInfixOf` contents (documentBuffer (sourceDocument stale)))
      check "stale rejection preserves disk" . (=="agent saved\n") =<< BS.readFile source
      twoProposal<-prompt runtime "write-two" (stale {dialog=Nothing}) >>= modal runtime
      let changeSecond doc | fmap filePath (documentFile doc)==Just secondSource = doc {documentBuffer=replaceSelection (Selection 0 0) "user change " (documentBuffer doc)}
                           | otherwise = doc
          otherEdited=twoProposal {buffers=M.map changeSecond (buffers twoProposal)}
      secondProposal<-actDialog runtime 0 otherEdited >>= modal runtime
      twoRejected<-actDialog runtime 0 secondProposal >>= done runtime
      secondAnswer<-response "two-write-b"
      check "approving one file cannot bless stale reads of another" (maybe False hasError secondAnswer)
      check "other file disk survives stale cross-file write" . (=="second original\n") =<< BS.readFile secondSource
      check "other unsaved buffer survives stale cross-file write" (any (\doc -> fmap filePath (documentFile doc)==Just secondSource && contents (documentBuffer doc)=="user change second original\n") (M.elems (buffers twoRejected)))
      let unblocked=twoRejected {dialog=Nothing}
      waiting<-prompt runtime "wait" unblocked >>= await runtime "streamed waiting update" (T.isInfixOf "waiting for cancellation" . conversationText)
      cancelling<-send runtime "cancel" [] waiting
      cancelled<-done runtime cancelling
      check "session cancellation notification sent" . any ((==Just ("session/cancel"::T.Text)).field "method") =<< logged
      let pasteDraft text=fst . handleEvent (V.EvPaste (TE.encodeUtf8 text))
          press key mods=fst . handleEvent (V.EvKey key mods)
          draft=pasteDraft "λ" cancelled
          multiline=pasteDraft "next" (press V.KEnter [V.MShift] draft)
          selected=press (V.KChar 'a') [V.MCtrl] multiline
          copiedDraft=press (V.KChar 'c') [V.MCtrl] selected
          window=fromMaybe (error "conversation window") (activeWindow multiline)
          clickStatus needle current=case [r | (r,i,_)<-statusItemRects current,needle `T.isInfixOf` fst (statusItems current !! i)] of
            r:_ -> handleEvent (V.EvMouseDown (left r) (top r) V.BLeft []) current
            [] -> error ("missing status action: "++T.unpack needle)
          applyEvent event current=let (next,effects)=handleEvent event current in snd <$> conversationEffects runtime fallback next effects
      check "composer is a compact thought bubble without buttons or divider"
        (height (composerRect cancelled window)==1 && height (composerRect multiline window)==2 && width (composerRect multiline window)==12 &&
         "•." `T.isInfixOf` snapshot multiline && not (" Query " `T.isInfixOf` T.intercalate "\n" (init (T.lines (snapshot multiline)))))
      let sized text=composerRect (draftBuffer (newBuffer text) cancelled) window
          edge r=left r+width r
          available=width (bounds window)-6
          wide=T.replicate 10 "界"<>"\nshort"
          wideDesktop=draftAt (newBuffer wide) (Selection 0 0) cancelled
          wideRect=composerRect wideDesktop window
          clicked=fst (handleEvent (V.EvMouseDown (left wideRect+6) (top wideRect) V.BLeft []) wideDesktop)
      check "draft width follows the longest display line and keeps its right edge fixed"
        (width (sized wide)==21 && width (sized "\t123456789")==18 &&
         edge (sized wide)==edge (sized "") && edge (sized wide)==left (bounds window)+width (bounds window)-4 &&
         width (sized (T.replicate 200 "x"))==available && width (sized "tiny")==12)
      check "clicking a right-aligned draft locates the Unicode caret"
        (caret (composerSelection clicked)==3)
      let tall=foldl (\d _ -> press V.KEnter [V.MShift] d) multiline [1..15::Int]
          shrunk=press (V.KChar 'z') [V.MCtrl] (press (V.KChar 'z') [V.MCtrl] multiline)
      check "thought bubble caps at twelve rows and scrolls to the caret"
        (height (composerRect tall window)==12 && fst (composerScroll tall window)>0)
      check "undoing newlines shrinks the thought bubble"
        (height (composerRect shrunk window)==1)
      check "composer supports Unicode, newline, and clipboard without changing transcript"
        (contents (composerBuffer multiline)=="λ\nnext" && clipboard copiedDraft=="λ\nnext" && conversationText multiline==conversationText cancelled)
      check "status newline works even with an empty draft"
        (contents (composerBuffer (fst (clickStatus "Newline" cancelled)))=="\n" && null (snd (clickStatus "Newline" cancelled)))
      forM_ [False,True] $ \replying -> forM_ [False,True] $ \available -> do
        let visible=multiline {agentSteering=available,agentReplying=replying}
            label=if available then "Ctrl+Enter Steer" else "Ctrl+Enter Steer unavailable"
        check "steering shortcut reflects eligibility regardless of the busy indicator"
          (any (\(caption,action)->T.strip caption==label && (action/=Nothing)==available) (statusHints visible))
      let (options,_) = runCommand ChatInputOptions multiline
          optionsDialog=maybe (error "missing chat input settings") id (dialog options)
          selectedOptions=optionsDialog {fields=[Radio "Enter action" ["Query","Steer"] 1]}
          (selectedInput,saveInput)=submitDialog 0 selectedOptions options
          (cancelledInput,cancelEffects)=submitDialog 1 selectedOptions options
      check "Options chat input selects and persists the human default"
        (chatSubmit selectedInput==SteerSubmit && saveInput==[SaveChatSubmit SteerSubmit] && dialog selectedInput==Nothing &&
         chatSubmit cancelledInput==QuerySubmit && null cancelEffects && any (\(_,_,items)->any (\(MenuItem label _ command)->label=="Chat input..." && command==ChatInputOptions) items) menus)
      withEditorFixture "child-fixture" multiline $ \fixtures->do
        forM_ [QuerySubmit,SteerSubmit] $ \submitChoice -> forM_ [False,True] $ \replying -> forM_ ["","child-fixture"] $ \target -> forM_ [False,True] $ \available -> do
          let chatConfigured=(if T.null target then selectConversationView "" "Primary" fixtures else selectConversationView target "Child" fixtures)
                {chatSubmit=submitChoice,agentReplying=replying,agentSteering=available,childAgentSteering=available,agentQueued=2}
              queryMods=if submitChoice==QuerySubmit then [] else [V.MCtrl]
              steerMods=if submitChoice==SteerSubmit then [] else [V.MCtrl]
              queryHint=(if submitChoice==QuerySubmit then "Enter " else "Ctrl+Enter ")<>(if replying then "Queue query" else "Query")
              steerHint=(if submitChoice==SteerSubmit then "Enter " else "Ctrl+Enter ")<>(if available then "Steer" else "Steer unavailable")
              (steeredDraft,steerEffects)=handleEvent (V.EvKey V.KEnter steerMods) chatConfigured
          check "both shortcut labels follow the primary or child composer default"
            (queryHint `T.isInfixOf` snapshot chatConfigured && steerHint `T.isInfixOf` snapshot chatConfigured)
          check "Query remains reachable by shortcut and click when steering is unavailable"
            (snd (handleEvent (V.EvKey V.KEnter queryMods) chatConfigured)==[editorEffect QuerySubmit chatConfigured] &&
             snd (clickStatus (if replying then "Queue query" else "Query") chatConfigured)==[editorEffect QuerySubmit chatConfigured])
          if available then
            check "available steering is clickable and invokes its configured shortcut"
              (steerEffects==[editorEffect SteerSubmit chatConfigured] && snd (clickStatus "Steer" chatConfigured)==steerEffects)
          else do
            let narrow=chatConfigured {screenSize=(26,snd (screenSize chatConfigured))}
                (direct, directEffects)=runCommand (SubmitChat SteerSubmit) chatConfigured
            check "unavailable steering preserves draft and queue without emitting a submission"
              (null steerEffects && null directEffects && status steeredDraft==steeringUnavailable && status direct==steeringUnavailable &&
               contents (composerBuffer steeredDraft)==contents (composerBuffer chatConfigured) &&
               composerSelection steeredDraft==composerSelection chatConfigured && agentQueued steeredDraft==2 &&
               (steerHint,Nothing) `elem` [(T.strip label,action) | (label,action)<-statusHints chatConfigured])
            check "Query remains a clickable action on a narrow display"
              (any (\(_,_,action)->action==Right (V.EvKey V.KEnter queryMods)) (statusItemRects narrow))
          forM_ [[V.MShift],[V.MCtrl,V.MShift]] $ \mods -> do
            let (newline,effects)=handleEvent (V.EvKey V.KEnter mods) chatConfigured
            check "Shift+Enter always inserts newline without sending" (null effects && bufferLength (composerBuffer newline)==bufferLength (composerBuffer chatConfigured)+1)
      check "status steering sends the advertised action"
        (snd (clickStatus "Steer" (multiline {agentSteering=True,agentReplying=True}))==[editorEffect SteerSubmit multiline])
      submitted<-uncurry (conversationEffects runtime fallback) (clickStatus "Query" (pasteDraft "stream" cancelled)) >>= done runtime . snd
      check "status Query posts draft into transcript and clears input" (T.null (contents (composerBuffer submitted)) && not (agentReplying submitted))
      let codeDraft=press V.KDown [] (pasteDraft "value = 42" (press (V.KChar ' ') [] (press (V.KChar '>') [] submitted)))
      codeSubmitted<-applyEvent (V.EvKey V.KEnter []) codeDraft >>= done runtime
      codeMessages<-logged
      let codePrompts=[params | entry<-codeMessages,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
          sentText=case reverse codePrompts of
            params:_->case field "prompt" params :: Maybe [Value] of
              Just (first:_)->field "text" first
              _->Nothing
            _->Nothing
      check "submitting a code draft sends code Markdown and clears the accepted raw draft"
        (sentText==Just (composerMarkdown (contents (composerBuffer codeDraft))) && T.null (contents (composerBuffer codeSubmitted)))
      busyDraft<-waitingPrompt runtime "composer busy" codeSubmitted
      preserved<-tickConversation runtime (pasteDraft "stream" busyDraft)
      queued<-applyEvent (V.EvKey V.KEnter []) preserved >>= await runtime "busy query acceptance" (\d->agentQueued d==1 && bufferLength (composerBuffer d)==0)
      check "Enter queues a query while replying and retains input during ticks"
        (contents (composerBuffer preserved)=="stream" && agentQueued queued==1 && T.null (contents (composerBuffer queued)) && "Enter Queue query" `T.isInfixOf` snapshot queued)
      drained<-withHumanMenuAction runtime AgentCancel Nothing (clickStatus "Cancel") queued >>= done runtime
      check "Cancel stops current response then queued query runs" (agentQueued drained==0 && not (agentReplying drained) && "Enter Query" `T.isInfixOf` snapshot drained)
      idleSettings<-agentSettingsReply runtime drained >>= id >>= either (error . T.unpack) pure
      check "idle availability is separate from the advertised provider capability"
        (not (agentSteering drained) && field "steering" idleSettings==Just True)
      idleDefault<-applyEvent (V.EvKey V.KEnter []) ((pasteDraft "idle direction" drained) {chatSubmit=SteerSubmit})
      check "default steering preserves the idle draft and displays the Query shortcut"
        (contents (composerBuffer idleDefault)=="idle direction" && "Ctrl+Enter Query" `T.isInfixOf` snapshot idleDefault &&
         "Enter Steer unavailable" `T.isInfixOf` snapshot idleDefault)
      steeringWait<-waitingPrompt runtime "steering active" drained
      check "negotiated steering is available while replying" (agentSteering steeringWait && "Ctrl+Enter Steer" `T.isInfixOf` snapshot steeringWait)
      refused<-applyEvent (V.EvKey V.KEnter [V.MCtrl]) (pasteDraft "direction" steeringWait {agentSteering=False})
      check "unsupported steering retains draft" (contents (composerBuffer refused)=="direction")
      refusedDefault<-applyEvent (V.EvKey V.KEnter []) ((pasteDraft "direction" steeringWait) {chatSubmit=SteerSubmit,agentSteering=False})
      check "default steering preserves unsupported draft" (contents (composerBuffer refusedDefault)=="direction")
      steered<-applyEvent (V.EvKey V.KEnter []) ((pasteDraft "direction" steeringWait) {chatSubmit=SteerSubmit}) >>= await runtime "steering delivered" (not . agentReplying)
      check "steering uses adapter extension and clears submitted draft" . any ((==Just ("_session/steering"::T.Text)).field "method") =<< logged
      sourceReceipt<-captureVersion (documentBuffer (sourceDocument cancelled))
      sameSource<-versionCurrent sourceReceipt (documentBuffer (sourceDocument steered))
      check "steering does not edit source or retain sent draft" (T.null (contents (composerBuffer steered)) && sameSource)
      let primaryRuntime=conversationAgents runtime
      steerHistory<-AH.historyAgent (AR.agentHub primaryRuntime) AH.Human (AR.primaryAgent primaryRuntime) 0 100
      check "primary steering is attributed by the hub to the human user seat" (case steerHistory of
        Right history->any (\event->AH.historyKind event=="steered" && AH.historyAuthor event==AH.Human && field "userSeat" (AH.historyDetail event)==Just True)
          (AH.historyEvents history)
        _->False)
      idleRace<-waitingPrompt runtime "idle race active" steered
      rejectedSteer<-submit runtime SteerSubmit (draftBuffer (newBuffer "idle-race") idleRace) >>= await runtime "idle race response" (not . agentReplying)
      check "primary idle race leaves steering draft unsent" (contents (composerBuffer rejectedSteer)=="idle-race")
      legacyWait<-waitingPrompt runtime "legacy steer active" rejectedSteer
      legacy<-submit runtime SteerSubmit (draftBuffer (newBuffer "legacy-steer") legacyWait) >>= connectionState runtime False "legacy steering retires provider"
      check "primary legacy detached steering stops safely and retains the draft" (contents (composerBuffer legacy)=="legacy-steer" && not (agentSteering legacy))
      restarted<-prompt runtime "stream" legacy >>= done runtime
      disconnected<-prompt runtime "disconnect" restarted >>= connectionState runtime False "provider EOF"
      reconnected<-prompt runtime "stream" disconnected >>= done runtime
      adoptedResume<-send runtime "load" ["0","  saved-id  "] reconnected >>= connectionState runtime True "resume session"
      resumed<-await runtime "adopted resumed session header" (T.isInfixOf "Session: saved-id" . conversationText) adoptedResume
      check "new session clears stale context usage" (agentContextUsage resumed==Nothing && " -- " `T.isInfixOf` snapshot resumed)
      check "conversation header follows resumed session" ("Session: saved-id" `T.isInfixOf` conversationText resumed)
      check "capability selects session/load" . any ((==Just ("session/load"::T.Text)).field "method") =<< logged
      afterTerminal<-if terminalAvailable
        then do
          pendingTerminal<-prompt runtime "terminal" resumed >>= modal runtime
          check "terminal requires explicit execution approval" (maybe False ((=="Run agent command").dialogTitle) (dialog pendingTerminal))
          completedTerminal<-actDialog runtime 0 pendingTerminal >>= done runtime
          output<-response "terminal-output-1"
          let terminalOutput=output >>= field "result" >>= field "output"
              -- ConPTY emits rendered VT updates, including cursor controls.
              outputMatches=if os=="mingw32" then maybe False ((==8).BS.length.TE.encodeUtf8) terminalOutput
                else terminalOutput==Just ("23456789"::T.Text)
          check "ACP terminal output and truncation use real backend" (outputMatches && (output >>= field "result" >>= field "truncated")==Just True)
          exit<-response "terminal-wait-1"
          check "ACP waits for real exit status" ((exit >>= field "result" >>= field "exitCode")==Just (9::Int))
          released<-response "terminal-after-release-1"
          check "released terminal cannot be reused" (maybe False hasError released)
          killDialog<-prompt runtime "terminal-kill" completedTerminal >>= modal runtime
          killed<-actDialog runtime 0 killDialog >>= done runtime
          killedExit<-response "terminal-wait-2"
          check "ACP terminal kill completes pending wait" ((killedExit >>= field "result" >>= field "exitCode")==Just (137::Int))
          rejectedTerminal<-prompt runtime "terminal-reject" killed >>= modal runtime
          deniedTerminal<-escape runtime rejectedTerminal >>= done runtime
          rejectedReply<-response "terminal-create-3"
          check "rejected terminal request gets error" (maybe False hasError rejectedReply)
          check "rejected terminal command never executes" . not =<< doesFileExist (root </> "should-not-exist")
          pure deniedTerminal
        else pure resumed
      -- Reconfiguration stops the old provider; the next handshake lacks resume support.
      current<-tickConversation runtime afterTerminal
      unsupported<-configure runtime ("no"::T.Text) current
      countBefore<-length . filter ((==Just ("session/load"::T.Text)).field "method") <$> logged
      gated<-send runtime "load" ["0","forbidden-id"] unsupported >>= connectionState runtime False "capability refusal"
      countAfter<-length . filter ((==Just ("session/load"::T.Text)).field "method") <$> logged
      check "resume is capability-gated" (countBefore==countAfter)
      dismissedFailure<-escape runtime gated
      shownBeforeClose<-send runtime "show" [] dismissedFailure
      pendingClosed<-prompt runtime "wide" shownBeforeClose
      let (closing,closeEffects)=runCommand Close pendingClosed
          oldPaint=conversationBodySnapshot "" closing
          oldSource=M.lookup "" (conversationViews closing) >>= conversationSource
      closed<-snd <$> conversationEffects runtime fallback closing closeEffects
      receivedClosed<-done runtime closed
      let closedSource=M.lookup "" (conversationViews receivedClosed) >>= conversationSource
          checkpoint=root </> "closed-conversation.checkpoint"
          expected=T.replicate 90 "reply-width "<>"\n\n```sh\nprintf 'live λ'\n```"
          replies value=do
            views<-field "conversationViews" value :: Maybe [Value]
            primary<-find ((==Just (""::T.Text)).field "target") views
            body<-field "body" primary
            items<-field "items" body :: Maybe [Value]
            pure (mapMaybe (\item->field "content" item >>= field "markdown") items :: [T.Text])
      check "closed output advances source without presenting or reopening its body"
        (closedSource/=Nothing && closedSource/=oldSource && conversationBodySnapshot "" receivedClosed==oldPaint &&
         not (any ((==Just "").conversationTargetFor receivedClosed) (windows receivedClosed)))
      writeCheckpoint checkpoint receivedClosed >>= either (error.T.unpack) pure
      saved<-decodeStrict' <$> BS.readFile checkpoint
      restoredClosed<-readCheckpoint checkpoint desktop >>= either (error.T.unpack) pure
      writeCheckpoint checkpoint restoredClosed >>= either (error.T.unpack) pure
      restoredSource<-decodeStrict' <$> BS.readFile checkpoint
      check "checkpoint preserves latest closed canonical source rather than stale painted rows"
        (maybe False (elem expected) (saved >>= replies) && maybe False (elem expected) (restoredSource >>= replies) &&
         not (any ((==Just "").conversationTargetFor restoredClosed) (windows restoredClosed)))
    -- User guidance reaches ACP as context, without changing the visible query.
    createDirectoryIfMissing True (root </> "config/thc")
    writeFile (root </> "config/thc/config.toml") "[editor.agent]\ncontext = 'Global guidance marker'\n"
    writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Project guidance marker'\n"
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      configured<-configure runtime ("yes"::T.Text) desktop
      guided<-prompt runtime "stream" configured >>= done runtime
      entries<-logged
      let prompts=[params | entry<-entries,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
          sent=json (last prompts)
      check "ACP receives global and project guidance with skill discovery"
        (all (`T.isInfixOf` sent) ["Global guidance marker","Project guidance marker","docs/agent-skills.md"])
      check "guidance is not repeated as a user chat bubble" (not ("Global guidance marker" `T.isInfixOf` conversationText guided))
      public<-agentSettingsReply runtime guided
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Deferred settings guidance'\n"
      info<-public
      check "agent settings read context on the reply worker, not during desktop capture"
        (case info of Right value->"Deferred settings guidance" `T.isInfixOf` json value; _->False)
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Project guidance marker'\n"
      again<-prompt runtime "stream" guided >>= done runtime
      repeated<-logged
      let latestPrompt=last [params | entry<-repeated,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
      check "unchanged guidance does not consume context again" (not ("Global guidance marker" `T.isInfixOf` json latestPrompt))
      let otherProject=root </> "other-project"
      createDirectory otherProject
      writeFile (otherProject </> "thc.toml") "[editor.agent]\ncontext = 'Not this conversation'\n"
      opened<-humanMenuAction runtime AgentGuidance (Just ["project",T.pack (root </> "thc.toml")]) again {sideTree=fmap (\tree->tree {treeRoot=otherProject}) (sideTree again)}
      check "context UI is a human-only command" (not (guestCommandAllowed AgentGuidance))
      check "context UI opens protected original project config for normal editing"
        (fmap (fmap filePath . documentFile) (activeDocument opened)==Just (Just (root </> "thc.toml")) && maybe False (protectedBuffer opened . sourceFixtureBuffer) (activeWindow opened))
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Updated project guidance'\n"
      updated<-prompt runtime "stream" guided >>= done runtime
      messages<-logged
      let latest=last [params | entry<-messages,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
      check "saved project context reaches the next query without reconnecting" ("Updated project guidance" `T.isInfixOf` json latest)
      waiting<-waitingPrompt runtime "context steering wait" updated
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Steering guidance marker'\n"
      steered<-submit runtime SteerSubmit (draftBuffer (newBuffer "direction") waiting) >>= await runtime "context steering completion" (not . agentReplying)
      steeringLog<-logged
      let lastSteer=last [params | entry<-steeringLog,field "method" entry==Just ("_session/steering"::T.Text),Just params<-[field "params" entry::Maybe Value]]
      check "primary steering requests host-owned idle handling" ((field "_meta" lastSteer >>= field "steering" >>= field "idleBehavior")==Just ("promptRequired"::T.Text))
      check "steering receives saved context updates" ("Steering guidance marker" `T.isInfixOf` json lastSteer)
      rejectionWait<-waitingPrompt runtime "rejected context steering wait" steered
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = 'Retry context marker'\n"
      pendingSteer<-submit runtime SteerSubmit (draftBuffer (newBuffer "reject-context") rejectionWait)
      rejectedSteer<-withEditorFixture "fixture-child" pendingSteer $ \childFixture->do
        let childWaiting=draftAt (newBuffer "child draft") (Selection 2 4) childFixture
        let settleHidden d=do
              next<-tickConversation runtime d
              answer<-agentSettingsReply runtime next
              settingsResult<-answer
              if either (const False) ((==Just False).field "replying") settingsResult
                then pure next else threadDelay 10000 >> settleHidden next
        hiddenRestored<-timeout 8000000 (settleHidden childWaiting) >>= maybe (error "Hidden primary steering did not settle") pure
        check "failed primary steering preserves selected child draft" (conversationTarget hiddenRestored=="fixture-child" && contents (composerBuffer hiddenRestored)=="child draft" && composerSelection hiddenRestored==Selection 2 4)
        restoredPrimary<-send runtime "show" [] hiddenRestored
        check "switching back restores rejected primary steering draft" (contents (composerBuffer restoredPrimary)=="reject-context")
        pure restoredPrimary
      afterRejection<-prompt runtime "stream" rejectedSteer >>= done runtime
      retryLog<-logged
      let retryPrompt=last [params | entry<-retryLog,field "method" entry==Just ("session/prompt"::T.Text),Just params<-[field "params" entry::Maybe Value]]
      check "rejected steering does not mark new context delivered" ("Retry context marker" `T.isInfixOf` json retryPrompt)
      writeFile (root </> "thc.toml") "[broken\n"
      failed<-prompt runtime "stream" afterRejection >>= await runtime "invalid context preparation" (\d -> not (agentReplying d) && "TOML" `T.isInfixOf` status d)
      check "invalid context preserves an existing draft without sending" (not (agentReplying failed) && contents (composerBuffer failed)==contents (composerBuffer afterRejection))
      writeFile (root </> "thc.toml") "[editor.agent]\ncontext = ''\n"
      _<-prompt runtime "stream" failed >>= done runtime
      pure ()
    -- A new runtime reads the saved provider configuration, without reconfiguring it.
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      restored<-send runtime "new" [] desktop >>= connectionState runtime True "persisted provider configuration"
      _<-send runtime "resume" [] restored
      pure ()
    let editorSessions=[(replicate 48 'a',"resume-a"::T.Text,root),(replicate 48 'b',"resume-b",root </> "other-project")]
        withEditor ident action=bracket (lookupEnv "THC_EDIT_SESSION" <* setEnv "THC_EDIT_SESSION" ident) (restoreEnvironment "THC_EDIT_SESSION") (const action)
        resumeId d=case [value | Just dg<-[dialog d],field'<-fields dg,value<-case field' of Input "Session ID" text _->[text]; SelectedInput "Session ID" text _->[text]; _->[]] of value:_->Just value; _->Nothing
    forM_ editorSessions $ \(ident,providerId,providerRoot) -> withEditor ident $ C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      offered<-send runtime "resume" [] desktop
      check "new editor session does not inherit another session resume ID" (resumeId offered==Just "")
      configured<-configure runtime ("yes"::T.Text) desktop {sideTree=fmap (\tree->tree {treeRoot=providerRoot}) (sideTree desktop)}
      _<-send runtime "load" ["0",providerId] configured >>= connectionState runtime True "per-editor resume record"
      sidecar<-(++".agent.json") <$> checkpointPath ident
      saved<-awaitResumeRecord sidecar providerId
      check "provider resume record is saved beside its editor checkpoint"
        ((saved >>= field "sessionId")==Just providerId && (saved >>= field "cwd")==Just providerRoot)
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      _<-send runtime "configure" ["0","not-the-saved-provider", "[]", "{}"] desktop
      pure ()
    beforeRecovery<-logged
    forM_ editorSessions $ \(ident,providerId,_) -> withEditor ident $ C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      preparedDraft<-send runtime "show" [] draftBase
      let savedDraft=draftAt (newBuffer "existing draft") (Selection 4 4) preparedDraft
      recovered<-recoveredBody "Retained conversation after a daemon crash" savedDraft
      idle<-tickConversation runtime recovered
      offered<-send runtime "resume" [] idle
      check "recovered editor selects its own provider resume ID" (resumeId offered==Just providerId)
      resumedSources<-sameBufferVersions recovered offered
      resumedDraft<-sameDraftRoot recovered offered
      check "reading resume metadata leaves recovered transcript and draft intact" (resumedSources && resumedDraft)
    afterRecovery<-logged
    check "recovery never starts a provider or sends a prompt automatically" (afterRecovery==beforeRecovery)
    forM_ editorSessions $ \(ident,providerId,providerRoot) -> withEditor ident $ C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      unrelated<-send runtime "load" ["0","unrelated-session-id"] desktop >>= done runtime
      check "an unrelated resume ID does not select another saved provider"
        (maybe False ((=="Cannot start agent").dialogTitle) (dialog unrelated))
      dismissedFailure<-escape runtime unrelated
      shown<-send runtime "show" [] dismissedFailure
      before<-length <$> logged
      loading<-send runtime "load" ["0",providerId] shown
      submitted<-submit runtime QuerySubmit (draftAt (newBuffer "stream") (Selection 6 6) loading)
      loaded<-done runtime submitted
      entries<-logged
      check "a query submitted during saved-provider startup binds to the selected provider"
        (bufferLength (composerBuffer loaded)==0 && any ((==Just ("session/prompt"::T.Text)).field "method") (drop before entries))
      let loads=[params | entry<-entries,field "method" entry==Just ("session/load"::T.Text),Just params<-[field "params" entry::Maybe Value]]
      check "explicit resume selects saved provider and working directory"
        (field "cwd" (last loads)==Just providerRoot)
      configured<-send runtime "options" [] loaded
      local<-captureConversationOperation runtime loaded >>= either (error . T.unpack) pure
      check "saved provider selection is local to the resumed editor"
        (Provider.executable (Session.operationProvider local)=="python3" && Session.operationProviderName local==Nothing &&
          case dialog configured of
            Just dg->any (\value->case value of ListBox _ choices _->"Use Default" `elem` choices; _->False) (fields dg)
            _->False)
    globalProvider<-decodeStrict' <$> BS.readFile (settings </> "agents.json")
    check "resuming a saved provider does not rewrite global configuration"
      ((globalProvider >>= field "launches" >>= field "Default" >>= field "executable")==Just ("not-the-saved-provider"::T.Text))
    C.withConsoles $ \consoles -> withConversation (ProviderPlugin.pluginAgentProvider Hide.AgentUI.plugin) (Just AgentTranscript.presentConversation) (Just ConversationInput.primaryInput) (Just ConversationInput.childInput) consoles $ \runtime -> do
      configured<-configure runtime ("yes"::T.Text) desktop
      answered<-prompt runtime ("wide\n"<>T.unwords (replicate 90 "user-width")) configured >>= done runtime >>= await runtime "adopted wide reply" (T.isInfixOf "live λ".conversationText)
      forM_ [150,36,120] $ \columns -> do
        let resized=fst (handleEvent (V.EvResize columns 30) answered)
            (zoomed,effects)=runCommand Zoom resized
        (_,effected)<-conversationEffects runtime fallback zoomed effects
        shown<-await runtime "resized live body" (bodyAtWidth "") effected
        first<-bodyEdge runtime "" False shown
        ended<-bodyEdge runtime "" True first
        let body=targetBody "" ended
            win=fromMaybe (error "missing resized live window") (activeWindow ended)
            available=width (bounds win)-2
            rows=splitStyled (bodyHighlight body)
            userRows=splitStyled (bodyHighlight (targetBody "" first))
            sent row=any (\(_,style)->case style of BubbleText _ True _->True; _->False) row
            received row=any (\(_,style)->case style of BubbleText _ False _->True; _->False) row
            columnsOf row=let text=styledContents row in displayColumn text (T.length text)
        check "live conversation publication replaces immutable body identity"
          (conversationBodySnapshot "" shown/=conversationBodySnapshot "" answered)
        check "resize then Zoom anchors live user bubbles at the right window edge"
          (not (null (filter sent userRows)) && all ((==available).columnsOf) (filter sent userRows))
        check "resize then Zoom lets long live replies span the available window"
          (maximum (0:map columnsOf (filter received rows))>available-16 && all ((<=available).columnsOf) rows)
        check "live reflow preserves exact shell payload"
          (map (\(_,_,language,raw)->(language,raw)) (bodyShellBlocks body)==[("sh","printf 'live λ'\n")])

      let hub=AR.agentHub (conversationAgents runtime)
          caps=AH.Capabilities False False False []
          driver=AH.AgentDriver root "layout-fixture" caps (const (pure (Right caps)))
            (\turn _ _ _->completedTurn turn (pure (Right emptyTurnResult))) (pure ()) (pure ()) (\_ _ _ _->pure (Right ()))
      child<-AH.registerAgent hub "Layout child" root driver >>= either (error . T.unpack) pure
      ticket<-AH.sendAgent hub AH.Human child (T.unwords (replicate 90 "child-user")) >>= either (error . T.unpack) pure
      _<-AH.waitAgent hub AH.Human child ticket 2000 >>= either (error . T.unpack) pure
      AH.recordAgentEvent hub child "output" (object ["text" .= (T.unwords (replicate 90 ("child-reply"::T.Text))<>"\n\n```sh\nprintf 'child λ'\n```" :: T.Text)])
      childView<-openChild runtime child answered >>= await runtime "adopted child layout" (\d->"child-reply" `T.isInfixOf` conversationText d && bodyAtWidth (AH.agentIdText child) d)
      let primaryRef=fromMaybe (error "primary view missing") (M.lookup "" (conversationViews childView) >>= conversationBodyRef)
          childRef=fromMaybe (error "child view missing") (M.lookup (AH.agentIdText child) (conversationViews childView) >>= conversationBodyRef)
          baseWindow=fromMaybe (error "child window missing") (activeWindow childView)
          paired primaryColumns childColumns=childView
            { conversationTarget=""
            , windows=[baseWindow {windowContent=PluginContent childRef,bounds=(bounds baseWindow) {width=childColumns}},
                baseWindow {windowId=windowId baseWindow+100,windowContent=PluginContent primaryRef,windowEditorMount=M.lookup "" (conversationViews childView) >>= conversationEditor,bounds=(bounds baseWindow) {width=primaryColumns}}] }

      forM_ [(148,62),(43,126)] $ \(primaryColumns,childColumns) -> do
        shown<-await runtime "paired body widths" (\d->bodyAtWidth "" d && bodyAtWidth (AH.agentIdText child) d) (paired primaryColumns childColumns)
        ended<-foldM (\current (target,columns,raw)->do
          first<-bodyEdge runtime target False current
          lastView<-bodyEdge runtime target True first
          let body=targetBody target lastView
              rows=splitStyled (bodyHighlight body)
              userRows=splitStyled (bodyHighlight (targetBody target first))
              sent row=any (\(_,style)->case style of BubbleText _ True _->True; _->False) row
              received row=any (\(_,style)->case style of BubbleText _ False _->True; _->False) row
              columnsOf row=let text=styledContents row in displayColumn text (T.length text)
          check "simultaneously visible chats anchor user bubbles to their own right edge"
            (not (null (filter sent userRows)) && all ((==columns-2).columnsOf) (filter sent userRows))
          check "inactive child and primary replies reflow at their own window width"
            (maximum (0:map columnsOf (filter received rows))>columns-18 && all ((<=columns-2).columnsOf) rows)
          check "each resized target retains its own exact executable shell body"
            (map (\(_,_,_,bodySource)->bodySource) (bodyShellBlocks body)==[raw])
          pure lastView) shown [("",primaryColumns,"printf 'live λ'\n"),(AH.agentIdText child,childColumns,"printf 'child λ'\n")]
        let before=map (`conversationBodySnapshot` ended) ["",AH.agentIdText child]
        unchanged<-tickConversation runtime ended
        let after=map (`conversationBodySnapshot` unchanged) ["",AH.agentIdText child]
        check "unchanged visible widths preserve prepared body identities" (before==after)

  where
    restore=maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME")
    restoreEnvironment name=maybe (unsetEnv name) (setEnv name)
    fallback desktop _=pure (False,desktop)
    chooseAllowOption (ListBox label options _) = ListBox label options (fromMaybe (error "Allow choice missing") (findIndex (=="Allow once") options))
    chooseAllowOption other = other
    isApproval dg=case purpose dg of AgentDialog action -> "approval:" `T.isPrefixOf` action; _ -> False

field :: FromJSON a => T.Text -> Value -> Maybe a
field key=parseMaybe (withObject "object" (.: K.fromText key))
json :: ToJSON a => a -> T.Text
json=TE.decodeUtf8 . BL.toStrict . encode
hasError :: Value -> Bool
hasError value=case field "error" value :: Maybe Value of Just _ -> True; _ -> False
findResponse :: T.Text -> [Value] -> Maybe Value
findResponse ident entries=case [entry | entry<-entries,field "id" entry==Just ident,field "method" entry==(Nothing::Maybe T.Text)] of entry:_ -> Just entry; [] -> Nothing
readMessages :: FilePath -> IO [Value]
readMessages path=do
  exists<-doesFileExist path
  if exists then mapMaybe decodeStrict' . B8.lines <$> BS.readFile path else pure []
conversationText :: Desktop -> T.Text
conversationText desktop=maybe "" (\body->let text=W.preparedWindowText body in contentSlice text 0 (contentLength text)) (conversationBodySnapshot (conversationTarget desktop) desktop)
conversationHighlight :: Desktop -> StyledText
conversationHighlight desktop=maybe [] bodyHighlight (conversationBodySnapshot (conversationTarget desktop) desktop)

bodyHighlight :: W.PreparedWindow -> StyledText
bodyHighlight body=case W.preparedWindowRows body of
  W.StyledRows rows->concat [runs sigils++maybe [] (\style->styledText style "\n") newline | StyledRow sigils newline _<-Vec.toList rows]
  _->styledText Plain (contentSlice (W.preparedWindowText body) 0 (contentLength (W.preparedWindowText body)))
  where
    runs Nil=[]
    runs (ConsChars text style rest)=(text,style):runs rest
    runs (ConsSigil glyph style _ rest)=(graphemeText glyph,style):runs rest

targetBody :: T.Text -> Desktop -> W.PreparedWindow
targetBody target desktop=fromMaybe (error "Missing prepared conversation body") (conversationBodySnapshot target desktop)

bodyShellBlocks :: W.PreparedWindow -> [(Int,Int,T.Text,T.Text)]
bodyShellBlocks=maybe [] (Vec.toList.W.textShellBlocks) . W.preparedWindowSemantics

bodyAtWidth :: T.Text -> Desktop -> Bool
bodyAtWidth target desktop=case M.lookup target (conversationViews desktop) of
  Just view | InstalledBody _ (Just (BodyControlReceipt _ columns _ _ _))<-conversationBody view->
    maybe False (\window->columns==max 1 (width (bounds window)-2)) (find ((==Just target).conversationTargetFor desktop) (windows desktop))
  _->False

-- Simulate inert restored installed text using the public retired publication
-- law; explicit Show must replace this exact visible frame in place.
recoveredBody :: T.Text -> Desktop -> IO Desktop
recoveredBody text desktop=do
  body<-W.prepareSemanticTextWindow "Conversation" (styledText Plain text)
    (W.TextSemantics W.CopyText Nothing Vec.empty Vec.empty W.ReadableWindow Vec.empty Vec.empty Vec.empty) >>= either (error.T.unpack) pure
  let reference=fromMaybe (error "Missing restored ref") (M.lookup "" (conversationViews desktop) >>= conversationBodyRef)
  W.retireWindowRef reference
  pure desktop {pluginWindows=M.insert reference body (pluginWindows desktop),
    retiredPluginWindows=S.insert reference (retiredPluginWindows desktop),
    conversationViews=M.adjust (\view->view {conversationBody=InstalledBody reference Nothing}) "" (conversationViews desktop)}

conversationActions :: Desktop -> [(Int,Int,T.Text,[T.Text])]
conversationActions desktop=maybe [] hostBodyActions (activeWindow desktop >>= windowConversationControls desktop)

-- Pump the same scoped presentation owner as App; protocol readiness alone is
-- deliberately insufficient for assertions about adopted transcript bodies.
tickPresented :: TextPresentation -> ConversationState -> Desktop -> IO Desktop
tickPresented presentation runtime desktop=do
  updated<-Conversation.tickConversation runtime desktop
  requests<-conversationBodyRequests runtime updated
  (prepared,results)<-tickTextPresentation presentation requests updated
  adoptConversationBodies runtime results prepared
check :: String -> Bool -> IO ()
check label success=unless success (error label)
temporary :: IO FilePath
temporary=do
  root<-getTemporaryDirectory
  (path,handle)<-openTempFile root "thc-conversation-check"
  hClose handle
  removeFile path
  createDirectory path
  canonicalizePath path

#ifndef mingw32_HOST_OS
-- A child process can block opening the write end without blocking a GHC
-- capability. Its acknowledgement proves that the capture reader has opened;
-- only the explicit gate writes or abandons the payload and releases EOF.
data HeldPayload = WriteHeldPayload | AbandonHeldPayload

withHeldRead :: FilePath -> FilePath -> String -> (MVar () -> MVar HeldPayload -> Async () -> IO a) -> IO a
withHeldRead server pipe payload action =
  withCreateProcess (proc "python3" [server,"held-pipe-writer",pipe,payload])
    {std_in=CreatePipe,std_out=CreatePipe} $ \input output _ child ->
      case (input,output) of
        (Just gate,Just ready) -> do
          opened<-newEmptyMVar
          release<-newEmptyMVar
          withAsync (do
            marker<-B8.hGetLine ready
            check "held read child acknowledges actual reader" (marker=="reader-ready")
            putMVar opened ()
            request<-takeMVar release
            let (signal,outcome)=case request of
                  WriteHeldPayload->("!","held read child writes the payload and exits")
                  AbandonHeldPayload->("x","held read child abandons the payload and exits")
            BS.hPut gate signal
            hFlush gate
            code<-waitForProcess child
            check (outcome++": "++show code) (code==ExitSuccess)) $ action opened release
        _ -> error "Held read child pipes missing"

waitForReader :: MVar () -> IO ()
waitForReader ready = do
  result<-timeout 3000000 (takeMVar ready)
  check "capture reader opens held FIFO before payload release" (result==Just ())
#endif

providerScript :: String
providerScript=unlines
  [ "import json,os,sys"
  , "sys.stdin.reconfigure(encoding='utf-8'); sys.stdout.reconfigure(encoding='utf-8',newline='\\n')"
  , "if len(sys.argv)==4 and sys.argv[1]=='held-pipe-writer':"
  , "  with open(sys.argv[2],'wb',buffering=0) as output:"
  , "    print('reader-ready',flush=True)"
  , "    request=sys.stdin.buffer.read(1)"
  , "    assert request in (b'!',b'x')"
  , "    if request==b'!': output.write(sys.argv[3].encode('utf-8'))"
  , "  sys.exit(0)"
  , "log=open(os.environ['THC_LOG'],'a',encoding='utf-8',buffering=1)"
  , "sid='fixture-session'; prompt=None; serial=0; terminal_serial=0; scenario=''"
  , "model='fixture-model'; effort='high'"
  , "def settings(): return [{'id':'model','name':'Model','category':'model','type':'select','currentValue':model,'options':[{'value':m,'name':m} for m in ['fixture-model','fixture-other']]},{'id':'reasoning_effort','name':'Reasoning effort','category':'thought_level','type':'select','currentValue':effort,'options':[{'value':e,'name':e} for e in ['high','ultra']]}]"
  , "def send(value):"
  , "  value['jsonrpc']='2.0'; print(json.dumps(value,ensure_ascii=False),flush=True)"
  , "def reply(ident,result): send({'id':ident,'result':result})"
  , "def call(ident,method,params): send({'id':ident,'method':method,'params':dict(params,sessionId=sid)})"
  , "def update(value): send({'method':'session/update','params':{'sessionId':sid,'update':value}})"
  , "def finish(reason='end_turn'):"
  , "  global prompt"
  , "  if prompt is not None: reply(prompt,{'stopReason':reason}); prompt=None"
  , "for line in sys.stdin:"
  , "  msg=json.loads(line); log.write(json.dumps(dict(msg,fixtureProcessId=os.getpid()),ensure_ascii=False)+'\\n')"
  , "  method=msg.get('method'); ident=msg.get('id'); params=msg.get('params',{})"
  , "  if method=='initialize':"
  , "    if os.environ.get('THC_CONNECT_GATE'): open(os.environ['THC_CONNECT_GATE'],'rb').read()"
  , "    reply(ident,{'protocolVersion':1,'agentCapabilities':{'loadSession':os.environ['THC_RESUME']=='yes'},'_meta':{'steering':{'supported':os.environ['THC_RESUME']=='yes'}}})"
  , "  elif method=='session/new': sid='fixture-session'; reply(ident,{'sessionId':sid,'configOptions':settings()})"
  , "  elif method=='session/load': sid=params['sessionId']; reply(ident,{})"
  , "  elif method=='session/set_config_option':"
  , "    if params['configId']=='model': model=params['value']"
  , "    else: effort=params['value']"
  , "    reply(ident,{'configOptions':settings()})"
  , "  elif method=='session/cancel':"
  , "    if os.environ.get('THC_CANCEL_GATE'): open(os.environ['THC_CANCEL_GATE'],'rb').read()"
  , "    finish('cancelled')"
  , "  elif method=='_session/steering':"
  , "    if os.environ.get('THC_STEER_GATE'): open(os.environ['THC_STEER_GATE'],'rb').read()"
  , "    reply(ident,{'outcome':'failed' if params['prompt'][0]['text']=='reject-context' else 'promptRequired' if params['prompt'][0]['text']=='idle-race' else 'startedNewTurn' if params['prompt'][0]['text']=='legacy-steer' else 'injected'}); finish()"
  , "  elif method=='session/prompt':"
  , "    prompt=ident; scenario=params['prompt'][0]['text'].splitlines()[0]"
  , "    if scenario=='stream':"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'# Hello\\n\\n**bold'}})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':' text**\\n'}})"
  , "      update({'sessionUpdate':'tool_call','toolCallId':'fixture-tool','title':'Local tool','status':'pending','rawInput':{'argument':'original argument'}})"
  , "      update({'sessionUpdate':'tool_call_update','toolCallId':'fixture-tool','status':'completed','rawOutput':{'answer':'exact response'}})"
  , "      update({'sessionUpdate':'usage_update','used':300000,'size':400000})"
  , "      update({'sessionUpdate':'usage_update','used':148000,'size':400000})"
  , "      update({'sessionUpdate':'usage_update','used':-1,'size':0})"
  , "      finish()"
  , "    elif scenario.startswith('Human answer to ask_user question '): finish()"
  , "    elif scenario=='```': finish()"
  , "    elif scenario=='paging':"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':json.loads(params['prompt'][0]['text'].splitlines()[1])}})"
  , "      finish()"
  , "    elif scenario=='wide':"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':('reply-width '*90)+'\\n\\n```sh\\nprintf \\\'live λ\\\'\\n```'}})"
  , "      finish()"
  , "    elif scenario=='tool-run':"
  , "      for n,title in enumerate(['Read files','Run tests','Check output']):"
  , "        update({'sessionUpdate':'tool_call','toolCallId':'run-'+str(n),'title':title,'status':'pending','rawInput':'run argument'})"
  , "        update({'sessionUpdate':'tool_call_update','toolCallId':'run-'+str(n),'status':'failed' if n==2 else 'completed','rawOutput':'run result'})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'Between tool runs.'}})"
  , "      update({'sessionUpdate':'tool_call','toolCallId':'isolated','title':'Isolated call','status':'completed'})"
  , "      finish()"
  , "    elif scenario=='permission':"
  , "      serial+=1; call('permission-'+str(serial),'session/request_permission',{'toolCall':{'title':'Fixture action'},'options':[{'optionId':'allow','name':'Allow once','kind':'allow_once'},{'optionId':'deny','name':'Reject','kind':'reject_once'}]})"
  , "    elif scenario=='write':"
  , "      serial+=1; call('read-'+str(serial),'fs/read_text_file',{'path':os.environ['THC_SOURCE']})"
  , "    elif scenario=='slow-shutdown':"
  , "      call('shutdown-read','fs/read_text_file',{'path':os.path.join(os.path.dirname(os.environ['THC_SOURCE']),'slow-source')})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'shutdown file sent'}})"
  , "    elif scenario=='slow-cancel':"
  , "      call('cancel-read','fs/read_text_file',{'path':os.path.join(os.path.dirname(os.environ['THC_SOURCE']),'slow-source')})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'cancel file sent'}})"
  , "    elif scenario=='slow-files':"
  , "      call('slow-read','fs/read_text_file',{'path':os.path.join(os.path.dirname(os.environ['THC_SOURCE']),'slow-source')})"
  , "      call('slow-write','fs/write_text_file',{'path':os.environ['THC_SOURCE'],'content':'must not overwrite'})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'file requests sent'}})"
  , "    elif scenario in ['slow-replaced','slow-private']:"
  , "      call(scenario+'-head','fs/read_text_file',{'path':os.path.join(os.path.dirname(os.environ['THC_SOURCE']),'slow-source')})"
  , "      call(scenario+'-source','fs/read_text_file',{'path':os.environ['THC_SOURCE'],'line':1,'limit':1})"
  , "      update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'guarded requests sent'}})"
  , "    elif scenario=='warden-review': call('advice-1','fs/read_text_file',{'path':os.environ['THC_SOURCE']})"
  , "    elif scenario=='write-two': call('two-read-a','fs/read_text_file',{'path':os.environ['THC_SOURCE']})"
  , "    elif scenario=='wait': update({'sessionUpdate':'agent_message_chunk','content':{'type':'text','text':'waiting for cancellation'}})"
  , "    elif scenario=='disconnect': sys.exit(0)"
  , "    elif scenario.startswith('terminal'):"
  , "      terminal_serial+=1"
  , "      command=\"printf 'λ0123456789'; sleep 0.1; exit 9\" if scenario=='terminal' else ('touch should-not-exist' if scenario=='terminal-reject' else 'sleep 30')"
  , "      executable='/bin/sh'"
  , "      if os.name=='nt':"
  , "        executable=sys.executable"
  , "        command=\"import sys,time;print('0123456789',end='',flush=True);time.sleep(0.1);sys.exit(9)\" if scenario=='terminal' else (\"open('should-not-exist','w').close()\" if scenario=='terminal-reject' else 'import time;time.sleep(30)')"
  , "      call('terminal-create-'+str(terminal_serial),'terminal/create',{'command':executable,'args':['-c',command],'outputByteLimit':8})"
  , "  elif method is None and isinstance(ident,str):"
  , "    if ident=='slow-write' or ident in ['slow-replaced-source','slow-private-source']: finish()"
  , "    elif ident=='advice-1': call('advice-2','fs/read_text_file',{'path':os.environ['THC_SOURCE']})"
  , "    elif ident=='advice-2': pass"
  , "    elif ident=='two-read-a': call('two-read-b','fs/read_text_file',{'path':os.environ['THC_SECOND']})"
  , "    elif ident=='two-read-b': call('two-write-a','fs/write_text_file',{'path':os.environ['THC_SOURCE'],'content':'first approved\\n'})"
  , "    elif ident=='two-write-a': call('two-write-b','fs/write_text_file',{'path':os.environ['THC_SECOND'],'content':'should be rejected\\n'})"
  , "    elif ident=='two-write-b': finish()"
  , "    elif ident.startswith('permission-') or ident.startswith('write-'): finish()"
  , "    elif ident.startswith('read-'): call('write-'+str(serial),'fs/write_text_file',{'path':os.environ['THC_SOURCE'],'content':'agent saved\\n'})"
  , "    elif ident.startswith('terminal-create-'):"
  , "      if 'error' in msg: finish()"
  , "      else:"
  , "        tid=msg['result']['terminalId']; call('terminal-wait-'+str(terminal_serial),'terminal/wait_for_exit',{'terminalId':tid})"
  , "        if scenario=='terminal-kill': call('terminal-kill-'+str(terminal_serial),'terminal/kill',{'terminalId':tid})"
  , "    elif ident.startswith('terminal-wait-'): call('terminal-output-'+str(terminal_serial),'terminal/output',{'terminalId':tid})"
  , "    elif ident.startswith('terminal-output-'): call('terminal-release-'+str(terminal_serial),'terminal/release',{'terminalId':tid})"
  , "    elif ident.startswith('terminal-release-'): call('terminal-after-release-'+str(terminal_serial),'terminal/output',{'terminalId':tid})"
  , "    elif ident.startswith('terminal-after-release-'): finish()"
  ]

splitStyled :: StyledText -> [StyledText]
splitStyled=map fst . splitStyledText

styleRanges :: StyledText -> [(Int,Int,Style)]
styleRanges=snd . mapAccumL (\offset (text,style)->let end=offset+T.length text in (end,(offset,end,style))) 0

hasStyledChar :: Char -> Style -> StyledText -> Bool
hasStyledChar wanted style=any (\(text,actual)->actual==style && T.any (==wanted) text)
