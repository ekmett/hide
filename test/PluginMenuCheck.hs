-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : PluginMenuCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module PluginMenuCheck (checks) where

import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall,try)
import Control.Monad (forM_,unless,void)
import Data.Aeson
import Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Hide.Plugin.Provider (ProviderLaunch(..))
import System.Timeout (timeout)
import Hide.Plugin.Command
import Hide.Plugin.Menu
import Hide.Plugin.ConversationSession
import qualified Hide.Plugin.Form as Form
import qualified Hide.Plugin.Sidebar as Sidebar
import qualified Hide.ConversationMenus as ConversationMenus

data SessionReply = SessionForm (Form.PreparedForm (MenuOrigin,Int) SessionReply)
  | SessionRequest (ConversationRequest Int)

checks :: IO ()
checks=do
  escaped<-newIORef (pure True)
  withRegistry $ \registry->withMenus ["help"] $ \menus->do
    let codec=Codec Null Right id
        definition=CommandDef "example.independent" "Independent extension" codec codec (\() value->pure (Right value))
        right :: Show e => Either e a -> a
        right=either (error . show) id
        check label condition=unless condition (error label)
    command<-right <$> registerCommand registry definition
    let contribution ident group order=MenuDef ident "help" group order ident "" False (menuAction registry command (const (Right (String ident))) (\_ -> pure))
    first<-right <$> contributeMenu menus (contribution "example.z" "contents" 10)
    _<-right <$> contributeMenu menus (contribution "example.a" "contents" 10)
    before<-right <$> contributeMenu menus (contribution "example.before" "about" 100)
    duplicate<-contributeMenu menus (contribution "example.z" "about" 0)
    check "duplicate contribution cannot replace a live action" (duplicate==Left (DuplicateMenu "example.z"))
    unknownSlot<-contributeMenu menus ((contribution "example.unknown-slot" "contents" 0) {contributionSlot="missing"})
    check "unknown named slot fails instead of disappearing" (unknownSlot==Left (UnknownSlot "missing"))
    snapshot<-menuSnapshot menus
    check "named groups, order and ID determine entry order" (map (menuName . menuReference) snapshot==["example.before","example.a","example.z"])
    reply<-invokeMenu menus first ()
    check "independent declaration invokes retained typed arguments" (reply==Right (String "example.z"))
    _<-retireMenu menus first
    replacement<-right <$> contributeMenu menus (contribution "example.z" "contents" 10)
    old<-invokeMenu menus first ()
    current<-menuCurrent menus first
    check "retired contribution cannot redirect queued calls or late adoption" (old==Left (StaleMenu "example.z") && not current && menuGeneration first/=menuGeneration replacement)
    cross<-withMenus ["help"] $ \other->do
      separate<-right <$> contributeMenu other (contribution "example.z" "contents" 10)
      check "same ID and numeric generation in new scope have distinct wire epoch" (menuGeneration separate==menuGeneration first && menuEpoch separate/=menuEpoch first)
      invokeMenu other first ()
    check "contribution refs cannot cross session scopes" (case cross of Left (StaleMenu "example.z")->True; _->False)
    unknown<-invokeMenu menus first () -- remove replacement to exercise missing entry
    check "old lifetime remains stale while replacement exists" (unknown==Left (StaleMenu "example.z"))
    _<-retireMenu menus replacement
    missing<-invokeMenu menus replacement ()
    check "unknown entry fails explicitly" (missing==Left (UnknownMenu "example.z"))
    entered<-newEmptyMVar
    release<-newEmptyMVar
    slow<-right <$> registerCommand registry (CommandDef "example.slow" "Slow" codec codec (\() value->putMVar entered () >> takeMVar release >> pure (Right value)))
    pending<-right <$> contributeMenu menus (MenuDef "example.slow" "help" "contents" 20 "Slow" "" False (menuAction registry slow (const (Right Null)) (\_ -> pure)))
    worker<-async (invokeMenu menus pending ())
    began<-timeout 1000000 (takeMVar entered)
    check "slow handler admitted" (began==Just ())
    retired<-timeout 1000000 (retireMenu menus pending)
    check "menu handler does not hold contribution lock" (retired==Just (Right ()))
    putMVar release ()
    finished<-wait worker
    live<-menuCurrent menus pending
    check "retired in-flight result is ineligible for adoption" (finished==Right Null && not live)
    _<-retireCommand registry (commandRef command)
    unavailable<-menuSnapshot menus
    check "command retirement withdraws every dependent contribution" (null unavailable)
    staleCommand<-invokeMenu menus before ()
    check "retired command is refused by menu admission" (case staleCommand of Left (MenuCommandError StaleCommand{})->True; _->False)
    fresh<-right <$> registerCommand registry definition
    alive<-right <$> contributeMenu menus (MenuDef "example.escape" "help" "contents" 0 "Escape" "" False (menuAction registry fresh (const (Right Null)) (\_ -> pure)))
    withMenus ["help"] $ \prepared->do
      _<-right <$> contributeMenu prepared (MenuDef "example.lazy-metadata" "help" "contents" 0 "Lazy" "" (error "metadata was not prepared") (menuAction registry fresh (const (Right Null)) (\_ -> pure)))
      snapshotResult<-try (menuSnapshot prepared) :: IO (Either ErrorCall [MenuItem])
      check "metadata is fully evaluated before publication on its owner" (case snapshotResult of Left _->True; _->False)
    writeIORef escaped (menuCurrent menus alive)
  closed<-readIORef escaped >>= id
  unless (not closed) (error "closing menu scope invalidates escaped refs")
  withRegistry $ \registry->withMenus ["context.messages"] $ \menus->do
    calls<-newIORef (0::Int)
    let codec=Codec Null Right id
        definition=CommandDef "example.projected" "Projected" codec codec (\_ value->modifyIORef' calls (+1) >> pure (Right value))
        right :: Show e => Either e a -> a
        right=either (error . show) id
    command<-right <$> registerCommand registry definition
    reference<-right <$> contributeMenu menus (MenuDef "example.projected" "context.messages" "source" 0 "Projected" "" False
      (menuAction registry command (\context->Right (Number (fromIntegral (context::Int)))) (\_ -> pure)))
    projected<-invokeMenu menus reference 7
    unless (projected==Right (Number 7)) (error "typed menu arguments must come from captured host context")
    refused<-right <$> contributeMenu menus (MenuDef "example.refused-projection" "context.messages" "source" 1 "Refused" "" False
      (menuAction registry command (const (Left "No captured location")) (\_ -> pure)))
    refusal<-invokeMenu menus refused 8
    invoked<-readIORef calls
    unless (refusal==Left (MenuCommandError (CommandRejected "No captured location")) && invoked==1)
      (error "failed argument projection must not invoke the typed handler")
    withMenus ["context.messages"] $ \mapped->do
      let original=MenuDef "example.mapped" "context.messages" "source" 0 "Mapped" "" False
            (menuAction registry command (\context->Right (Number (fromIntegral context))) (\_ ->pure))
      identity<-right <$> contributeMenu mapped (mapMenu id (\_ ->pure) original)
      identically<-invokeMenu mapped identity 7
      unless (identically==projected) (error "menu identity mapping changed invocation")
      composed<-right <$> contributeMenu mapped ((mapMenu (+3) (\_ ->pure) (mapMenu (*2) (\_ ->pure) original)) {menuId="example.composed"})
      composition<-invokeMenu mapped composed 2
      unless (composition==Right (Number 10)) (error "menu context maps do not compose")
      _<-retireCommand registry (commandRef command)
      current<-menuCurrent mapped composed
      unless (not current) (error "mapped menu lost its original command lifetime")
  withMenus ["tools","options"] $ \menus->do
    let forms=Sidebar.Sidebar fst (const "") SessionForm SessionForm (\_->pure ()) (\_->pure ()) (\_ _->pure ())
        publisher=MenuPublisher (contributeMenu menus) (void . retireMenu menus)
        captured (_,receipt)=Right (ConversationTarget receipt True "private-resume-id")
        originalLaunch=ProviderLaunch "codex-acp" ["--stdio"] [("TOKEN","private-value")]
        unsavedLaunch=ProviderLaunch "unsaved-acp" [] [("TOKEN","unsaved-private-value")]
        operation (_,receipt)=Right (ConversationOperationTarget receipt originalLaunch
          (if receipt==23 then Nothing else Just "Default")
          (if receipt==20 then ["Default","Other"] else ["Default"])
          (if receipt==20 then ["Other"] else [])
          (if receipt==24 then Just "Invalid agents.json" else Nothing)
          (if receipt==22 || receipt==23 then Just (CreateLaunch,"Unsaved",unsavedLaunch) else Nothing) (receipt==3) (receipt/=10))
        check label condition=unless condition (error label)
    ConversationMenus.withConversationMenus forms publisher captured operation SessionRequest cancelConversationAction $ do
      metadata<-menuSnapshot menus
      let reference name=case [menuReference item | item<-metadata,menuName (menuReference item)==name] of
            ref:_->ref; _->error "Missing declared session menu"
      resumed<-async (invokeMenu menus (reference "hide.agents.resume") (HumanMenu,1)) >>= wait
      case resumed of
        Right (SessionForm prepared)->do
          let initial=case Form.formSpec prepared of Form.InputFormSpec _ _ value _->Just value; _->Nothing
          check "plugin Resume declares a private form and keeps the remembered ID"
            (Form.formDisclosure (Form.formReference prepared)==Form.PrivateForm && initial==Just "private-resume-id")
          let privateMarker="private-invalid-session"
              maximumId=T.replicate 4096 "x"
              overlongId=privateMarker<>T.replicate (4097-T.length privateMarker) "x"
          forM_ ["   ",overlongId] $ \value->do
            invalid<-Form.invokeFormAction prepared (HumanMenu,2) (Form.TextValue value)
            check "plugin Resume rejects invalid ID lengths without echoing their contents" (case invalid of
              Left (InvalidArguments reason)->"4096" `T.isInfixOf` reason && not (privateMarker `T.isInfixOf` reason)
              _->False)
          forM_ ['\t','\n','\NUL'] $ \control->do
            invalid<-Form.invokeFormAction prepared (HumanMenu,2) (Form.TextValue (T.snoc privateMarker control<>"invalid"))
            check "private Resume form rejects embedded controls without echoing the input" (case invalid of
              Left (InvalidArguments reason)->not (privateMarker `T.isInfixOf` reason)
              _->False)
          boundary<-Form.invokeFormAction prepared (HumanMenu,2) (Form.TextValue (" "<>maximumId<>" "))
          check "plugin Resume accepts an ID of exactly 4096 characters after trimming"
            (case boundary of Right (SessionRequest (ResumeConversation 1 sid))->sid==maximumId; _->False)
          loaded<-async (Form.invokeFormAction prepared (HumanMenu,2) (Form.TextValue "  another-id  ")) >>= wait
          check "Resume trims input and retains the original receipt across a changed context"
            (case loaded of Right (SessionRequest (ResumeConversation 1 "another-id"))->True; _->False)
        _->error "Declared Resume did not prepare its form"
      refused<-async (invokeMenu menus (reference "hide.agents.new") (AgentMenu,1)) >>= wait
      check "plugin New requires the human independently of menu metadata" (case refused of Left (MenuCommandError CommandRejected{})->True; _->False)
      configured<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,3)
      case configured of
        Right (SessionForm prepared)->do
          let initial=case Form.formSpec prepared of
                Form.InputsFormSpec _ fields _->M.fromList [(Form.inputId field,Form.inputInitial field) | field<-fields]
                _->error "Provider form must expose its named inputs"
          check "provider prefill is private"
            (Form.formDisclosure (Form.formReference prepared)==Form.PrivateForm)
          result<-Form.invokeFormAction prepared (HumanMenu,4) (Form.InputValues initial)
          check "provider form roundtrips launch privately against its original receipt"
            (case result of Right (SessionRequest (ConfigureConversation 3 (SaveProvider EditLaunch "Default" launch)))->launch==originalLaunch; _->False)
          denied<-Form.invokeFormAction prepared (AgentMenu,3) (Form.InputValues initial)
          check "agent cannot submit a retained provider form" (case denied of Left CommandRejected{}->True; _->False)
          invalid<-Form.invokeFormAction prepared (HumanMenu,3)
            (Form.InputValues (M.insert "environment" "{\"BAD=NAME\":\"value\"}" initial))
          check "provider form privately retains invalid process environment for correction" (case invalid of
            Right (SessionForm retry)->Form.formDisclosure (Form.formReference retry)==Form.PrivateForm &&
              case Form.formSpec retry of
                Form.InputsFormSpec _ fields _->any ((=="{\"BAD=NAME\":\"value\"}").Form.inputInitial) fields
                _->False
            _->False)
        _->error "Declared provider menu did not prepare its form"
      single<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,21)
      case single of
        Right (SessionForm chooser)->do
          check "the sole saved launch still has an Add option"
            (case Form.formSpec chooser of
              Form.ChoiceFormSpec _ _ options _ _->lookup "add" options==Just "Add launch…"
              _->False)
          created<-Form.invokeFormAction chooser (HumanMenu,25) (Form.TextValue "add")
          case created of
            Right (SessionForm form)->do
              let values=M.fromList [("name",""),("executable",""),("arguments","[]"),("environment","{}")]
              check "Add opens a private blank launch without inheriting settings"
                (Form.formDisclosure (Form.formReference form)==Form.PrivateForm && case Form.formSpec form of
                  Form.InputsFormSpec "Add agent launch" inputs _->
                    M.fromList [(Form.inputId input,Form.inputInitial input) | input<-inputs]==values
                  _->False)
              let named=M.insert "name" "Default" values
              invalidAdd<-Form.invokeFormAction form (HumanMenu,25) (Form.InputValues named)
              case invalidAdd of
                Right (SessionForm retry)->do
                  result<-Form.invokeFormAction retry (HumanMenu,25)
                    (Form.InputValues (M.insert "executable" "another-acp" named))
                  check "correcting Add input retains create intent and the original receipt"
                    (case result of
                      Right (SessionRequest (ConfigureConversation 21 (SaveProvider CreateLaunch "Default" launch)))->
                        launch==ProviderLaunch "another-acp" [] []
                      _->False)
                _->error "Invalid Add did not reopen its form"
            _->error "Add did not open a launch form"
        _->error "Single persisted launch did not show the chooser"
      invalid<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,24)
      case invalid of
        Right (SessionForm reload)->do
          check "invalid catalogue offers a private reload without fallback profiles"
            (Form.formDisclosure (Form.formReference reload)==Form.PrivateForm && case Form.formSpec reload of
              Form.ChoiceFormSpec "Agents" "Invalid agents.json" [("reload","Reload launch settings")] "reload" "Reload"->True
              _->False)
          result<-Form.invokeFormAction reload (HumanMenu,25) (Form.TextValue "reload")
          check "reload carries the original host receipt"
            (case result of Right (SessionRequest (ConfigureConversation 24 ReloadProviderLaunches))->True; _->False)
        _->error "Invalid catalogue did not offer reload"
      chooser<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,20)
      case chooser of
        Right (SessionForm prepared)->do
          check "saved agent chooser privately identifies the current launch separately from the choices" (case Form.formSpec prepared of
            Form.ChoiceFormSpec _ "Current launch: Default" [("edit",_),("add","Add launch…"),("reload","Reload launch settings"),("launch:Default","Use Default"),("launch:Other","Use Other"),("remove","Remove saved launch…")] "launch:Default" _->
              Form.formDisclosure (Form.formReference prepared)==Form.PrivateForm
            _->False)
          selected<-Form.invokeFormAction prepared (HumanMenu,21) (Form.TextValue "launch:Other")
          check "choosing a saved launch injects only its name and the original receipt" (case selected of
            Right (SessionRequest (ConfigureConversation 20 (SelectProvider "Other")))->True
            _->False)
          reloaded<-Form.invokeFormAction prepared (HumanMenu,21) (Form.TextValue "reload")
          check "a valid saved catalogue can be explicitly reloaded" (case reloaded of
            Right (SessionRequest (ConfigureConversation 20 ReloadProviderLaunches))->True
            _->False)
          removal<-Form.invokeFormAction prepared (HumanMenu,21) (Form.TextValue "remove")
          case removal of
            Right (SessionForm candidates)->do
              check "removal lists only eligible launches in a private form"
                (Form.formDisclosure (Form.formReference candidates)==Form.PrivateForm && case Form.formSpec candidates of
                  Form.ChoiceFormSpec _ _ [("Other","Other")] "Other" "Continue"->True
                  _->False)
              proposed<-Form.invokeFormAction candidates (HumanMenu,21) (Form.TextValue "Other")
              case proposed of
                Right (SessionForm confirmation)->do
                  check "removal confirmation identifies the launch and stays private"
                    (Form.formDisclosure (Form.formReference confirmation)==Form.PrivateForm && case Form.formSpec confirmation of
                      Form.ConfirmationFormSpec _ "Remove “Other” from the launch catalogue." "Remove"->True
                      _->False)
                  denied<-Form.invokeFormAction confirmation (AgentMenu,21) (Form.TextValue "")
                  check "an agent cannot submit a retained removal confirmation"
                    (case denied of Left CommandRejected{}->True; _->False)
                  confirmed<-Form.invokeFormAction confirmation (HumanMenu,21) (Form.TextValue "")
                  check "confirmation submits only the captured name and receipt"
                    (case confirmed of Right (SessionRequest (ConfigureConversation 20 (RemoveProvider "Other")))->True; _->False)
                _->error "Removal did not require confirmation"
            _->error "Removal did not show eligible launches"
          edit<-Form.invokeFormAction prepared (HumanMenu,21) (Form.TextValue "edit")
          check "the chooser can open the current launch for editing" (case edit of
            Right (SessionForm form)->case Form.formSpec form of Form.InputsFormSpec{}->True; _->False
            _->False)
        _->error "Named launches did not produce a chooser"
      let checkRetry receipt prompt=do
            retry<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,receipt)
            check "the retry chooser separates the draft from the current launch and retains the sole saved choice"
              (case retry of
                Right (SessionForm prepared)->Form.formDisclosure (Form.formReference prepared)==Form.PrivateForm &&
                  case Form.formSpec prepared of
                    Form.ChoiceFormSpec _ label [("edit","Edit current launch…"),("add","Add launch…"),("reload","Reload launch settings"),("retry","Retry unsaved launch…"),("launch:Default","Use Default")] "retry" _->label==prompt
                    _->False
                _->False)
            case retry of
              Right (SessionForm prepared)->do
                let readExecutable response=case response of
                      Right (SessionForm form)->case Form.formSpec form of
                        Form.InputsFormSpec _ inputs _->lookup "executable" [(Form.inputId field,Form.inputInitial field) | field<-inputs]
                        _->Nothing
                      _->Nothing
                edit<-Form.invokeFormAction prepared (HumanMenu,receipt) (Form.TextValue "edit")
                draft<-Form.invokeFormAction prepared (HumanMenu,receipt) (Form.TextValue "retry")
                check "Edit and Retry open distinct prefill values"
                  (readExecutable edit==Just "codex-acp" && readExecutable draft==Just "unsaved-acp")
              _->error "Expected a chooser for the unsaved launch"
      checkRetry 22 "Current launch: Default"
      checkRetry 23 "Choose an agent launch"
      contextual<-invokeMenu menus (reference "hide.agents.context") (HumanMenu,5)
      case contextual of
        Right (SessionForm prepared)->do
          check "context scope defaults to project and is readable"
            (Form.formDisclosure (Form.formReference prepared)==Form.ReadableForm &&
              case Form.formSpec prepared of Form.ChoiceFormSpec _ _ _ "project" _->True; _->False)
          result<-Form.invokeFormAction prepared (HumanMenu,6) (Form.TextValue "global")
          check "context form keeps the captured project/provider receipt"
            (case result of Right (SessionRequest (OpenConversationContext 5 GlobalContext))->True; _->False)
          denied<-Form.invokeFormAction prepared (AgentMenu,5) (Form.TextValue "project")
          check "readable context form does not grant agent input" (case denied of Left CommandRejected{}->True; _->False)
        _->error "Declared context menu did not prepare its form"
      opened<-invokeMenu menus (reference "hide.agents.open") (HumanMenu,7)
      copied<-invokeMenu menus (reference "hide.agents.copy") (HumanMenu,8)
      check "Open and raw copy pass captured host receipts without a form"
        (case (opened,copied) of
          (Right (SessionRequest (OpenConversation 7)),Right (SessionRequest (CopyRawConversation 8)))->True
          _->False)
      busyProvider<-invokeMenu menus (reference "hide.agents.provider") (HumanMenu,10)
      busyCopy<-invokeMenu menus (reference "hide.agents.copy") (HumanMenu,10)
      check "busy conversation refuses provider settings while preserving raw copy"
        (case (busyProvider,busyCopy) of
          (Left (MenuCommandError CommandRejected{}),Right (SessionRequest (CopyRawConversation 10)))->True
          _->False)
      let cancelRef=reference "hide.agents.cancel"
      immediate<-menuCancelsConversation menus cancelRef
      queued<-invokeMenu menus cancelRef (HumanMenu,9)
      check "Cancel is owned synchronously and cannot queue a later worker action"
        (immediate && case queued of Left InvalidMenu{}->True; _->False)
      _<-retireMenu menus cancelRef
      retired<-menuCancelsConversation menus cancelRef
      check "retired Cancel contribution cannot cancel a later turn" (not retired)
  putStrLn "plugin menu checks passed"
