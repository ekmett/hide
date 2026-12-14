-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- | Shared fixtures for conversation input, menus and persisted state.
module ConversationFixture
  ( draftBuffer, draftAt, sameDraftRoot, editorEffect, submit
  , sessionMenuAction, humanMenuAction, withHumanMenuAction
  , withConversationMenusFixture, withConversationMenuOwners
  , withObservedResumeWrites, readSavedResumeRecord, field, check, temporary
  ) where

import Control.Concurrent (threadDelay)
import qualified Control.Concurrent.STM as STM
import Control.Exception (IOException,try)
import Control.Monad (unless,when)
import Data.Aeson (FromJSON,Value,eitherDecodeStrict',decodeStrict',withObject,(.:))
import qualified Data.Aeson.Key as K
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import Data.IORef (newIORef,readIORef,writeIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe,isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hide.Buffer (Buffer,Selection(..))
import Hide.Conversation (ConversationState,captureConversationOperation,conversationEffects)
import qualified Hide.Conversation as Conversation
import qualified Hide.ConversationMenus as ConversationMenus
import Hide.DocumentationHost (withDocsCommands)
import Hide.Files (filePath)
import qualified Hide.MenuCommands as MenuHost
import Hide.Model
import Hide.Plugin.BufferHost (captureVersion,versionCurrent)
import qualified Hide.Plugin.ConversationSession as Session
import qualified Hide.Plugin.Editor as Editor
import qualified Hide.Plugin.Menu as HideMenu
import qualified Hide.Plugin.Provider as Provider
import qualified Hide.SidebarCommands as SidebarHost
import System.Directory (canonicalizePath,createDirectory,getTemporaryDirectory,removeFile)
import System.IO (hClose,openTempFile)
import System.Timeout (timeout)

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
            let retryChoice choices=fromMaybe 0 (lookup "Retry unsaved launch…" (zip choices [0..]))
            editForm<-case (command,dialog form,values) of
              (AgentOptions,Just dg,_) | PluginChoiceForm{}<-purpose dg,length values>=3->
                act (runCommand DialogAccept (form {dialog=Just dg {fields=
                  [ListBox label choices (retryChoice choices) | ListBox label choices _<-fields dg]}})) >>= bounded "Agent edit form" . opened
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
                      ,Session.operationProvider target==expected,Session.operationConfigurable target,isNothing (Session.operationProviderRetry target)
                      ,maybe True (\selected->Session.operationCurrentProviderName target==Just selected) name->pure next
                    Right target | command==AgentOptions,[name]<-values,Session.operationCurrentProviderName target==Just name,
                      Session.operationConfigurable target->pure next
                    Right _ | command==AgentGuidance,_:expectedPath:_<-values
                      ,(filePath <$> (documentFile =<< activeDocument next))==Just (T.unpack expectedPath)->pure next
                    _->threadDelay 1000 >> adopted next
            accepted<-act (runCommand DialogAccept typed)
            admitted<-bounded "Conversation form submission" (submitted accepted)
            if command `elem` [AgentOptions,AgentGuidance] then bounded "Conversation operation adoption" (adopted admitted) else pure admitted

sameDraftRoot :: Desktop -> Desktop -> IO Bool
sameDraftRoot before after=captureVersion (composerBuffer before) >>= \version->versionCurrent version (composerBuffer after)

editorEffect :: ChatSubmit -> Desktop -> Effect
editorEffect action d=SubmitEditor (fromMaybe (error "Missing editor mount") (activeEditorMount d))
  (if action==QuerySubmit then Editor.DefaultEditor else Editor.AlternateEditor) HideMenu.HumanMenu

submit :: ConversationState -> ChatSubmit -> Desktop -> IO Desktop
submit runtime action d=let (next,effects)=runCommand (SubmitChat action) d in
  snd <$> conversationEffects runtime (\value _->pure (False,value)) next effects

type ResumeWrite = FilePath -> Provider.ProviderLaunch -> FilePath -> T.Text -> IO (Either T.Text ())

-- Observe the actual atomic writer before opening its destination. In
-- particular, a reader should never contend with Windows file replacement.
withObservedResumeWrites :: ((ResumeWrite -> ResumeWrite) -> (String -> FilePath -> T.Text -> IO (Maybe Value)) -> IO a) -> IO a
withObservedResumeWrites action=do
  receipts<-STM.newTQueueIO
  let observe persist path launch cwd sid=do
        result<-persist path launch cwd sid
        STM.atomically (STM.writeTQueue receipts (sid,either (const False) (const True) result))
        pure result
      await label path expected=do
        completed<-timeout 5000000 (STM.atomically (STM.readTQueue receipts))
        case completed of
          Nothing->fail (label++": Resume writer did not finish")
          Just (sid,_) | sid/=expected->fail (label++": Resume writer completed for an unexpected acquisition")
          Just (_,False)->fail (label++": Resume writer rejected the save")
          Just (_,True)->readSavedResumeRecord label path expected
  action observe await

readSavedResumeRecord :: String -> FilePath -> T.Text -> IO (Maybe Value)
readSavedResumeRecord label path expected=do
  loaded<-try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case loaded of
    Left _->fail (label++": Resume record could not be read after the write")
    Right bytes->case decodeStrict' bytes of
      Just record | field "sessionId" record==Just expected->pure (Just record)
      _->fail (label++": Resume record did not contain the expected session ID")

field :: FromJSON a => T.Text -> Value -> Maybe a
field key=parseMaybe (withObject "object" (.: K.fromText key))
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
