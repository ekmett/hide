-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : MenuCommandsCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module MenuCommandsCheck (checks) where
import Control.Concurrent (threadDelay)
import Control.Exception (bracket,bracket_,finally)
import Control.Concurrent.MVar
import System.Directory (canonicalizePath,getCurrentDirectory,getTemporaryDirectory,createDirectory,removeFile,removePathForcibly)
import System.Environment (lookupEnv,setEnv,unsetEnv)
import Control.Monad (forM_,unless)
import Data.Aeson
import qualified Data.Text as T
import qualified Graphics.Vty as V
import Data.List (findIndex)
import System.Timeout (timeout)
import Hide.Commands (configuredBindings, contributedBindingCommands)
import qualified Hide.Bindings as Bindings
import qualified Data.Map.Strict as M
import qualified Hide.App as App
import Hide.Buffer (bufferLineAt,contents,newBuffer)
import Hide.DocumentationHost
import Hide.Accessibility (SemanticAudience(..),sourceSemantics)
import System.FilePath ((</>))
import System.IO (openTempFile,hClose)
import qualified Data.Text.IO as TIO
import Hide.Keybindings
import Hide.MenuCommands
import Hide.Model
import Hide.Plugin.Command (withRegistry,registerCommand,CommandDef(..),Codec(..))
import qualified Hide.Plugin.Menu as Plugin
import Hide.Links (applyLink,followEditorLink,followLink,prepareMarkdown)
import Hide.SidebarCommands (withSidebarCommands,sidebarEffects,tickSidebar)
import MenuExtension
import Data.Aeson.Types (parseEither)
import Hide.GuestAccess (beginGuestInput,guestKeyboardAllowed,guestTransitionAllowed)
import Hide.Protocol
import qualified Hide.Protocol as Protocol
import Hide.Frontend (decodeKey)
import Hide.RemoteTerminal (terminalEventInput)
import Hide.RemoteWindow
import Hide.Window (nativeCommands, nativeCommandsFor, nativeMenuEventFor, nativeMenuShortcut)

checks :: IO ()
checks=do
  configured<-lookupEnv "hide_datadir"
  case configured of
    Just directory->runChecks directory
    Nothing->do
      directory<-getCurrentDirectory
      withDataDirectory directory (runChecks directory)
  helpSearchChecks

withDataDirectory :: FilePath -> IO a -> IO a
withDataDirectory directory action=
  bracket (lookupEnv "hide_datadir" <* setEnv "hide_datadir" directory)
    (maybe (unsetEnv "hide_datadir") (setEnv "hide_datadir")) (const action)

helpSearchChecks :: IO ()
helpSearchChecks=bracket temporary removePathForcibly $ \directory->
  withDataDirectory directory $ do
    createDirectory (directory </> "docs")
    let query="needle [literal](https://example.test)"
        original=directory </> "docs" </> "contents.md"
        guide=directory </> "docs" </> "start.md"
    writeFile (directory </> "README.md") "# Test editor"
    TIO.writeFile original "# Contents\n\n[Start](start.md)"
    TIO.writeFile guide ("# Chapter\n\n"<>query<>"\n")
    TIO.writeFile (directory </> "outside.md") (query<>" outside corpus")
    canonicalGuide<-canonicalizePath guide
    withSidebarCommands $ \sidebar->withDocsCommands $ \docs->withMenuCommands docs $ \host->
      withHelpSearchMenu docs host sidebar $ do
        metadata<-Plugin.menuSnapshot (menuContributions host)
        reference<-case [ref | item<-metadata,let ref=Plugin.menuReference item,Plugin.menuName ref=="hide.help.search"] of
          [ref]->pure ref
          _->error "Missing Help search contribution"
        prepared<-prepareMarkdown 76 original "" "# Contents\n\n[Start](start.md)"
        let (opened,_)=applyLink prepared (initialDesktop (80,25))
            tab=V.EvKey (V.KChar '\t') []
            enter=V.EvKey V.KEnter []
            initial=(fst (handleEvent tab opened)) {contributedMenus=metadata,menusActive=True}
            core=sidebarEffects sidebar (\current requests->if null requests then pure (False,current) else error "Unexpected Help search effect")
            tick current=tickMenus host core current >>= tickSidebar sidebar core
            await label predicate start=timeout 5000000 (loop start) >>= maybe (error label) pure
              where loop current=do
                      updated<-tick current
                      if predicate updated then pure updated else threadDelay 5000 >> loop updated
            check label condition=unless condition (error label)
            position state=(\w->(selection w,scrollRow w,scrollColumn w)) <$> activeWindow state
            isResult state=maybe False documentPrivate (activeDocument state)
            expired state=status state=="Documentation search expired."
            reattach state=state {sessionAttachment=sessionAttachment state+1}
            openSearch label state=do
              (_,pending)<-menuEffects host core state [InvokeMenu reference Plugin.HumanMenu Nothing]
              await label ((/=Nothing) . dialog) pending
        (_,denied)<-menuEffects host core initial [InvokeMenu reference Plugin.AgentMenu Nothing]
        check "guest cannot open the documentation search form" (dialog denied==Nothing)
        (_,attachmentPending)<-menuEffects host core initial [InvokeMenu reference Plugin.HumanMenu Nothing]
        expiredAttachment<-await "Help search opening survived attachment replacement" expired (reattach attachmentPending)
        check "pending Help search cannot install its form on another attachment" (dialog expiredAttachment==Nothing)
        (_,windowPending)<-menuEffects host core initial [InvokeMenu reference Plugin.HumanMenu Nothing]
        let replacedWindow=addDocument Nothing (newBuffer "other window") windowPending
        expiredWindow<-await "Help search opening survived a window change" expired replacedWindow
        check "pending Help search cannot install its form on another window" (dialog expiredWindow==Nothing)

        visible<-openSearch "Help search form did not open before attachment replacement" initial
        let typedVisible=fst (applyInput (Protocol.Paste query) visible)
        closed<-tick (reattach typedVisible)
        check "attachment replacement retires only the old visible Help form" (expired closed && dialog closed==Nothing)
        replacing<-openSearch "Help search form did not open before replacing the dialog" initial
        let otherDialog=Dialog "Another dialog" Information [] 0 ["OK"] []
        keptDialog<-tick ((reattach replacing) {dialog=Just otherDialog})
        check "retiring a stale Help form leaves an unrelated modal intact" (dialog keptDialog==Just otherDialog)
        beforeSubmit<-openSearch "Help search form did not reopen" initial
        let typedBeforeSubmit=fst (applyInput (Protocol.Paste query) beforeSubmit)
            (staleSubmit,staleRequest)=handleEvent enter (reattach typedBeforeSubmit)
        (_,refused)<-core staleSubmit staleRequest
        check "stale Help form is rejected before a worker starts" (expired refused && dialog refused==Nothing)

        let source=addDocument Nothing (newBuffer "ordinary source") initial
        sourceForm<-openSearch "Help search from an ordinary source did not open" source
        let (sourceSubmit,sourceRequest)=handleEvent enter (fst (applyInput (Protocol.Paste query) sourceForm))
        (_,sourceRunning)<-core sourceSubmit sourceRequest
        let messagesFocused=sourceRunning {problemsFocused=True}
        rejectedResult<-await "Help search result took focus from Messages" expired messagesFocused
        check "Help search on the same window does not take over a different focus owner"
          (problemsFocused rejectedResult && not (isResult rejectedResult) && dialog rejectedResult==Nothing)

        form<-openSearch "Documentation search form did not open" initial
        check "documentation search query is private" (not (guestKeyboardAllowed form))
        let typed=fst (applyInput (Protocol.Paste query) form)
            (submitted,request)=handleEvent enter typed
        (_,running)<-core submitted request
        results<-await "Documentation search result did not arrive" isResult running
        let result=maybe (error "Missing Help result") id (activeDocument results)
            excerpts=[sourceSemantics GuestSemantics results,sourceSemantics OwnerSemantics results {streamerMode=True}]
        check "help search links only to the bundled corpus and renders snippets inertly"
          (query `T.isInfixOf` contents (documentBuffer result) &&
            map (\(_,_,target)->target) (documentLinks result)==["hide-doc:docs/start.md#L3:0:1:chapter"] &&
            all (==object ["present" .= False,"readOnly" .= True]) excerpts)
        let selected=fst (handleEvent tab results)
        case snd (handleEvent enter selected) of
          [FollowLink origin target]->do
            forM_ ["hide-doc:outside.md#L1:0","hide-doc:docs/%2e%2e/outside.md#L1:0","hide-doc:https://example.test/#L1:0"] $ \outside->do
              (unchanged,packet)<-followEditorLink True selected origin outside
              check "Help result targets cannot leave the bundled corpus"
                (packet==Nothing && isResult unchanged && position unchanged==position selected)
            (linked,_)<-followEditorLink True selected origin target
            let (back,backEffects)=runCommand HelpBack linked
                (backAgain,_)=runCommand HelpBack back
            guestBack<-guestTransitionAllowed linked back backEffects
            check "opening a search result and going Back preserves both Help selections"
              ((activeDocument linked >>= documentMarkdownPath)==Just canonicalGuide &&
               position back==position selected && position backAgain==position initial &&
               (activeDocument backAgain >>= documentMarkdownPath)==Just original)
            check "guest cannot restore private search results through Help Back" (not guestBack)
          _->error "Help search result could not be opened by keyboard"

runChecks :: FilePath -> IO ()
runChecks dataDirectory=withDocsCommands $ \docs->withRegistry $ \registry->withMenuCommands docs $ \host->do
  runtimeLifecycleChecks docs
  extension<-either (error . show) pure =<< registerExtension registry (menuContributions host)
    (\context text->fmap PreparedDocument (prepareMarkdown (invocationColumns context) "/tmp/README.md" "" text))
  metadata<-Plugin.menuSnapshot (menuContributions host)
  let initial=(initialDesktop (80,25)) {contributedMenus=metadata,agentMenuRefs=menuAgentReferences host,menusActive=True}
      helpRef=case [Plugin.menuReference entry | entry<-metadata,Plugin.menuName (Plugin.menuReference entry)=="hide.help.contents"] of ref:_->ref; _->error "missing help contribution"
      check label condition=unless condition (error label)
      waitDoc desktop=do
        updated<-tickMenus host (\current _->pure (False,current)) desktop
        case activeDocument updated of
          Just _->pure updated
          _ | "failed" `T.isInfixOf` status updated || "expired" `T.isInfixOf` status updated->error (T.unpack (status updated))
            | otherwise->threadDelay 5000 >> waitDoc updated
      run desktop effects=do
        (_,queued)<-menuEffects host (\_ _->error "registered action missed menu worker") desktop effects
        timeout 5000000 (waitDoc queued) >>= maybe (error "menu worker did not complete") pure
  -- Configuration reaches an independently typed contribution, not a built-in alias.
  bracket temporary removePathForcibly $ \directory->do
    previous<-lookupEnv "XDG_CONFIG_HOME"
    bracket_ (setEnv "XDG_CONFIG_HOME" directory) (maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") previous) $ withKeybindings M.empty (contributedBindingCommands initial) $ \bindings->do
      TIO.writeFile (directory </> "thc.toml") "[editor.keybindings.terminal.source]\n\"example.manual\" = [\"Ctrl+Shift+J\"]\n"
      let base=initial {defaultDirectory=Just directory,keyBindings=either (error . show) id (configuredBindings (contributedBindingCommands initial) M.empty)}
          settle current=do
            next<-tickKeybindings bindings current
            if status next=="Reloading keybindings..." then threadDelay 1000 >> settle next else pure next
      started<-tickKeybindings bindings base
      let (reload,requests)=runCommand ReloadBindings started
      (_,pending)<-keybindingEffects bindings (\desktop _->pure (False,desktop)) reload requests
      loaded<-timeout 5000000 (settle pending) >>= maybe (error "runtime binding reload did not finish") pure
      let key=V.EvKey (V.KChar 'j') [V.MCtrl,V.MShift]
          (chosen,actions)=handleEvent key loaded
      check "TOML binds an actual contributed typed command" (actions==[InvokeMenu extension Plugin.HumanMenu Nothing])
      opened<-run chosen actions
      check "bound typed callback installs independent extension document"
        (maybe False (T.isInfixOf "Independent extension" . contents . documentBuffer) (activeDocument opened))
      let modal=prompt "Edit" Information [Input "Text" "draft" 5] loaded
      check "contributed remap cannot escape modal editing" (null (snd (handleEvent key modal)))
      guestKey<-either error pure (parseEither parseInput (object ["type" .= ("key"::T.Text),"key" .= ("j"::T.Text),"mods" .= (["ctrl","shift"]::[T.Text])]))
      guestRemap<-applyGuestInput guestKey (beginGuestInput loaded)
      check "contributed remap cannot grant guest authority" (case guestRemap of Left _->True; _->False)
      TIO.writeFile (directory </> "thc.toml") "[editor.keybindings.terminal.source]\n\"example.not-published\" = [\"Ctrl+Shift+J\"]\n"
      let (invalid,invalidRequests)=runCommand ReloadBindings loaded
      (_,invalidPending)<-keybindingEffects bindings (\desktop _->pure (False,desktop)) invalid invalidRequests
      retained<-timeout 5000000 (settle invalidPending) >>= maybe (error "invalid runtime reload did not finish") pure
      check "unpublished ID fails reload and retains validated runtime chord"
        ("Unknown" `T.isInfixOf` status retained && snd (handleEvent key retained)==actions)
      TIO.writeFile (directory </> "thc.toml") "[editor.keybindings.terminal.source]\n\"example.manual\" = []\n"
      let (unbinding,unbindingRequests)=runCommand ReloadBindings loaded
      (_,unbindingPending)<-keybindingEffects bindings (\desktop _->pure (False,desktop)) unbinding unbindingRequests
      unbound<-timeout 5000000 (settle unbindingPending) >>= maybe (error "runtime unbinding reload did not finish") pure
      let boundItem=case filter ((==extension) . Plugin.menuReference) metadata of item:_->item; _->error "missing bound extension"
      check "explicit empty list removes contributed chord and effective label"
        (null (snd (handleEvent key unbound)) && menuShortcut unbound (MenuItem "Extension" "F12" (contributionCommand unbound boundItem))=="")
  let (fromF1,effects)=handleEvent (V.EvKey (V.KFun 1) []) initial
  check "F1 resolves live contributed Help lifetime" (effects==[InvokeMenu helpRef Plugin.HumanMenu Nothing])
  help<-run fromF1 effects
  guidePath<-canonicalizePath (dataDirectory </> "docs" </> "README.md")
  installPath<-canonicalizePath (dataDirectory </> "docs" </> "install.md")
  let shownGuide d=maybe False ((==Just guidePath).documentMarkdownPath) (activeDocument d)
      foldText=case (activeWindow help,activeDocument help) of
        (Just w,Just doc)->T.unlines
          [bufferLineAt (documentBuffer doc) row | row<-take (windowContentRows help doc w) [scrollRow w..]]
        _->""
  check "80x25 F1 leads with keyboard help and first-use guide links"
    (shownGuide help && all (`T.isInfixOf` foldText)
      ["Editor guide","Shift+Tab","Install hide","Open, edit and save your first file","Navigate and arrange windows",
       "Switch buffer views","Install and connect an agent provider","Send your first query"])
  let (focusedLink,_) = handleEvent (V.EvKey (V.KChar '\t') []) help
  case snd (handleEvent (V.EvKey V.KEnter []) focusedLink) of
    [FollowLink origin target] | linkOriginCurrent focusedLink origin && target=="install.md" -> do
      (installed,_)<-followLink True focusedLink (linkOriginPath origin) target
      check "First F1 link opens the real bundled Installation guide"
        (maybe False ((==Just installPath).documentMarkdownPath) (activeDocument installed))
    _->error "First F1 keyboard link should be Installation"
  (_,preview)<-uncurry App.applyEffects (runCommand Help App.demoDesktop)
  check "The CLI Help preview opens the same bundled guide as F1" (shownGuide preview)
  let helpIndex=case findIndex (\(title,_,_)->title=="Help") menus of Just index->index; _->error "missing help slot"
      popup=initial {menu=Just (helpIndex,0)}
      (chosen,popupEffects)=handleEvent (V.EvKey V.KEnter []) popup
  check "Help popup invokes same exact contribution as F1" (popupEffects==effects)
  popupHelp<-run chosen popupEffects
  check "Help Contents opens the same bundled guide as F1" (shownGuide popupHelp)
  packet<-either error pure (parseEither parseInput (object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName extension,"registry" .= Plugin.menuEpoch extension,"generation" .= Plugin.menuGeneration extension]))
  let transport=object (frameMetadata "/tmp" initial++["menuCommands" .= map fst protocolMenuCommands])
  frame<-either error pure (parseRemoteFrame transport (replicate 25 (toJSON ([]::[Value]))))
  let extensionIndex=case findIndex ((==extension) . Plugin.menuReference) metadata of Just index->index; _->error "missing extension snapshot"
      nativeToken=length nativeCommands+extensionIndex
  nativePacket<-maybe (error "native contribution failed to resolve") pure (remoteNativeMenuInput frame 19 [11,nativeToken,19])
  check "native contribution transports exact ID and generation" (nativePacket==object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName extension,"registry" .= Plugin.menuEpoch extension,"generation" .= Plugin.menuGeneration extension])
  check "native old menu incarnation refuses extension event" (remoteNativeMenuInput frame 20 [11,nativeToken,19]==Nothing)
  check "local native catalogue retains exact registered action" (nativeMenuEventFor (nativeCommandsFor initial) 19 [11,nativeToken,19]==Just (contributionCommand initial (metadata !! extensionIndex)))
  check "native Help row carries its registered token and extension joins Help menu" (case lookup "Help" (remoteMenuLayout frame) of Just rows->any (\(title,_,token)->title=="Extension manual" && token==nativeToken) rows && any (\(title,_,token)->title=="Contents" && token>=length nativeCommands) rows; _->False)
  let profiles=either (error . show) id (configuredBindings [] (M.singleton "macos" (M.singleton "source" (M.singleton "hide.help.contents" ["Cmd+Shift+J"]))))
      configured=initial {nativeMac=True,videoMode=Just 3,keyBindings=profiles}
      helpCommand=case [contributionCommand configured item | item<-metadata,Plugin.menuReference item==helpRef] of command:_->command; _->error "missing live help command"
      configuredTransport=object (frameMetadata "/tmp" configured++["menuCommands" .= map fst protocolMenuCommands])
  configuredFrame<-either error pure (parseRemoteFrame configuredTransport (replicate 25 (toJSON ([]::[Value]))))
  check "configured keyboard Help invokes current registry lifetime" (snd (handleEvent (V.EvKey (V.KChar 'j') [V.MMeta,V.MShift]) configured)==effects)
  check "local and remote native Help keep effective shortcut on the registered token" (nativeMenuShortcut configured helpCommand==("j",9) && case lookup "Help" (remoteMenuLayout configuredFrame) of Just rows->any (\(title,shortcut,token)->title=="Contents" && shortcut==("j",9) && token>=length nativeCommands) rows; _->False)
  let modal=prompt "Edit" Information [Input "Text" "draft" 5] configured
  modalFrame<-either error pure (parseRemoteFrame (object (frameMetadata "/tmp" modal)) (replicate 25 (toJSON ([]::[Value]))))
  check "registered native Help has no source accelerator through a modal" (nativeMenuShortcut modal helpCommand==("",0) && all (\(_,rows)->all (\(_,shortcut,_)->shortcut==("",0)) rows) (remoteMenuLayout modalFrame))
  nativeInput<-either error pure (parseEither parseInput nativePacket)
  check "native emitted packet reaches same actual host invocation" (snd (applyInput nativeInput initial)==[InvokeMenu extension Plugin.HumanMenu Nothing])
  let (invoked,extensionEffects)=applyInput packet initial
  check "extension declaration reaches actual transported route" (extensionEffects==[InvokeMenu extension Plugin.HumanMenu Nothing])
  opened<-run invoked extensionEffects
  check "transported extension installs independent Markdown and links" (maybe False (T.isInfixOf "Independent extension" . contents . documentBuffer) (activeDocument opened) && maybe False (not . null . documentLinks) (activeDocument opened))
  guestExtension<-applyGuestInput packet (beginGuestInput initial)
  check "extension metadata cannot grant agent invocation" (case guestExtension of Left _->True; _->False)
  check "contributed Help has no generationless static menu route" (case parseEither parseInput (object ["type" .= ("menu"::T.Text),"command" .= ("hide.help.contents"::T.Text)]) of Left _->True; _->False)
  helpPacket<-either error pure (parseEither parseInput (object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName helpRef,"registry" .= Plugin.menuEpoch helpRef,"generation" .= Plugin.menuGeneration helpRef]))
  withMenuCommands docs $ \nextHost->do
    nextMetadata<-Plugin.menuSnapshot (menuContributions nextHost)
    let nextDesktop=initial {contributedMenus=nextMetadata,agentMenuRefs=menuAgentReferences nextHost}
    check "prior scope same name/generation cannot target a new session registry" (null (snd (applyInput helpPacket nextDesktop)))
  guestHelp<-applyGuestInput helpPacket (beginGuestInput initial)
  check "host-permitted help preserves agent origin" (case guestHelp of Right (_,requests)->requests==[InvokeMenu helpRef Plugin.AgentMenu Nothing]; _->False)
  stalePacket<-either error pure (parseEither parseInput (object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName extension,"registry" .= Plugin.menuEpoch extension,"generation" .= (Plugin.menuGeneration extension+100)]))
  let oversized=object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName extension,"registry" .= Plugin.menuEpoch extension,"generation" .= (9007199254740992::Integer)]
  check "contributed wire generations are bounded" (case parseEither parseInput oversized of Left _->True; _->False)
  check "stale transported generation cannot invoke extension" (null (snd (applyInput stalePacket initial)))
  -- Retire through the host owner while an admitted result is outstanding.
  (_,pending)<-menuEffects host (\_ _->error "missing host") initial [InvokeMenu extension Plugin.HumanMenu Nothing]
  requestMenuRetirement host extension
  threadDelay 100000
  refused<-tickMenus host (\current _->pure (False,current)) pending
  check "ordered host retirement precedes late reply adoption" (activeDocument refused==Nothing && all ((/=extension) . Plugin.menuReference) (contributedMenus refused))
  (_,queuedOld)<-menuEffects host (\_ _->error "missing host") refused [InvokeMenu extension Plugin.HumanMenu Nothing]
  check "queued retired action has no document and explicit refusal" (activeDocument queuedOld==Nothing && "stale" `T.isInfixOf` status queuedOld)
  requestMenuRetirement host helpRef
  withdrawnHelp<-tickMenus host (\current _->pure (False,current)) initial
  check "retired Help fallback row paints unavailable" (not (menuCommandAvailable withdrawnHelp Help))
  check "F1 cannot bypass retired Help through preview fallback" (null (snd (handleEvent (V.EvKey (V.KFun 1) []) withdrawnHelp)))
  entered<-newEmptyMVar
  finished<-newEmptyMVar
  blocked<-newEmptyMVar
  withMenuCommands docs $ \closingHost->do
    let unit=Codec Null (const (Right ())) (const Null)
        textCodec=Codec Null (\value->case value of String valueText->Right valueText; _->Left "Expected text") String
        slow=CommandDef "example.cancel-on-close" "Closing" unit textCodec
          (\_ ()->(putMVar entered () >> takeMVar blocked >> pure (Right "# Closed")) `finally` putMVar finished ())
    command<-either (error . show) pure =<< registerCommand registry slow
    reference<-either (error . show) pure =<< Plugin.contributeMenu (menuContributions closingHost)
      (Plugin.MenuDef "example.cancel-on-close" "help" "extensions" 20 "Closing" "" False
        (Plugin.menuAction registry command (const (Right ())) (\context valueText->fmap PreparedDocument (prepareMarkdown (invocationColumns context) "/tmp/README.md" "" valueText))))
    closingMetadata<-Plugin.menuSnapshot (menuContributions closingHost)
    let closingDesktop=initial {contributedMenus=closingMetadata,agentMenuRefs=menuAgentReferences closingHost}
    _<-menuEffects closingHost (\_ _->error "missing closing worker") closingDesktop [InvokeMenu reference Plugin.HumanMenu Nothing]
    began<-timeout 1000000 (takeMVar entered)
    check "closing worker starts" (began==Just ())
  joined<-tryTakeMVar finished
  check "session scope joins cancelled worker before registry closure" (joined==Just ())
  putStrLn "live menu command checks passed"

-- Exact refs remain the keyboard owner across retirement and replacement. These
-- checks use independently typed commands and the real host publication boundary.
runtimeLifecycleChecks :: DocsCommands -> IO ()
runtimeLifecycleChecks docs=bracket temporary removePathForcibly $ \directory->withMenuCommands docs $ \host->withRegistry $ \registry->do
  original<-either (error . show) pure =<< registerExtension registry (menuContributions host)
    (\context text->fmap PreparedDocument (prepareMarkdown (invocationColumns context) "/tmp/README.md" "" text))
  metadata<-Plugin.menuSnapshot (menuContributions host)
  let check label condition=unless condition (error label)
      config=M.fromList [("terminal",M.singleton "source" (M.fromList [("example.manual",["Ctrl+Shift+J"]),("hide.focus.source",["Ctrl+Shift+U"])])),
        ("graphical",M.singleton "source" (M.singleton "example.manual" ["Ctrl+Shift+J"])),
        ("macos",M.singleton "source" (M.singleton "example.manual" ["Cmd+Shift+J"]))]
      base=(initialDesktop (80,25)) {defaultDirectory=Just directory,contributedMenus=metadata,menusActive=True,agentMenuRefs=menuAgentReferences host}
      maps=either (error . show) id (configuredBindings (contributedBindingCommands base) config)
      bound=base {keyBindings=maps}
      key=V.EvKey (V.KChar 'j') [V.MCtrl,V.MShift]
      command d=effectiveBindings d >>= \bindings->Bindings.bindingAction bindings (V.KChar 'j') [V.MCtrl,V.MShift]
      wait bindings expected current=do
        next<-tickKeybindings bindings current
        if command next==Just expected then pure next else threadDelay 1000 >> wait bindings expected next
      bounded bindings expected current=timeout 5000000 (wait bindings expected current) >>= maybe (error "runtime catalogue refresh did not settle") pure
  check "catalogue capture cannot inspect document payloads"
    (contributedBindingCommands base {buffers=error "catalogue forced buffers"}==contributedBindingCommands base)
  let frameFor d=either error id (parseRemoteFrame (object (frameMetadata directory d)) (replicate 25 (toJSON ([]::[Value]))))
      packet reference=object ["type" .= ("menu"::T.Text),"command" .= Plugin.menuName reference,"registry" .= Plugin.menuEpoch reference,"generation" .= Plugin.menuGeneration reference]
      oldFrame=frameFor bound
      mac=bound {nativeMac=True,videoMode=Just 3}
      graphical=bound {videoMode=Just 3}
      originalCommand=RegisteredMenu original False
      label d=menuShortcut d (MenuItem "Extension manual" "F12" originalCommand)
  check "terminal and graphical labels use effective contributed map"
    (label bound=="Ctrl+Shift+J" && label graphical=="Ctrl+Shift+J")
  check "Mac label and native accelerator use the same contributed map"
    (label mac=="⇧⌘J" && nativeMenuShortcut mac originalCommand==("j",9))
  check "terminal and native decoded key packets retain exact contribution"
    (remoteBindingInput oldFrame key Nothing==Just (packet original) && (decodeKey (fromEnum 'j') 9 >>= \input->remoteBindingInput (frameFor mac) input Nothing)==Just (packet original))
  check "Mac contribution metadata publishes effective label"
    (case filter ((=="example.manual") . contributionId) (remoteContributions (frameFor mac)) of item:_->contributionKey item==label mac; _->False)
  check "remote Cocoa menu keeps configured contribution accelerator"
    (case lookup "Help" (remoteMenuLayout (frameFor mac)) of Just rows->any (\(title,shortcut,_)->title=="Extension manual" && shortcut==("j",9)) rows; _->False)
  let modal=prompt "Edit" Information [Input "Text" "draft" 5] mac
  check "modal published map cannot route contributed key"
    ((decodeKey (fromEnum 'j') 9 >>= \input->remoteBindingInput (frameFor modal) input Nothing)==Nothing && nativeMenuShortcut modal originalCommand==("",0))
  let builtinKey=V.EvKey (V.KChar 'u') [V.MCtrl,V.MShift]
  check "non-menu builtin chord keeps its raw transport route"
    (lookup "Ctrl+Shift+U" (remoteBindings oldFrame)==Just "hide.focus.source" && remoteBindingInput oldFrame builtinKey (terminalEventInput builtinKey)==terminalEventInput builtinKey)
  oldInput<-either error pure (parseEither parseInput (packet original))
  withKeybindings config (contributedBindingCommands base) $ \bindings->do
    retired<-retireMenuFromHost host original bound
    check "retired chord refuses before worker refresh" (null (snd (handleEvent key retired)))
    inert<-bounded bindings (Disabled "example.manual") retired
    check "retirement preserves inert ownership without invoking a default" (null (snd (handleEvent key inert)))
    withRegistry $ \replacementRegistry->do
      replacement<-either (error . show) pure =<< registerExtension replacementRegistry (menuContributions host)
        (\context text->fmap PreparedDocument (prepareMarkdown (invocationColumns context) "/tmp/README.md" "" text))
      publication<-publishMenuFromHost host replacement
      check "replacement publishes through existing host" (publication==Right ())
      published<-tickMenus host (\current _->pure (False,current)) retired
      let pendingFrame=frameFor published
          pendingKey=remoteBindingInput pendingFrame key (terminalEventInput key)
      check "actual pending publication frame consumes inert contributed chord" (pendingKey==Nothing)
      check "pending frame projects explicit inert ownership" (lookup "Ctrl+Shift+J" (remoteBindings pendingFrame)==Just "")
      check "actual retired old-ref frame consumes missing contribution chord" (remoteBindingInput (frameFor retired) key (terminalEventInput key)==Nothing)
      check "actual retired inert-map frame consumes missing contribution chord" (remoteBindingInput (frameFor inert) key (terminalEventInput key)==Nothing)
      replaced<-bounded bindings (RegisteredMenu replacement False) published
      let (chosen,actions)=handleEvent key replaced
      check "replacement refresh routes current exact registration" (actions==[InvokeMenu replacement Plugin.HumanMenu Nothing] && replacement/=original)
      check "queued old-frame shortcut cannot redirect to replacement" (null (snd (applyInput oldInput replaced)))
      let disabledOldFrame=oldFrame {remoteMenus=replicate (length (remoteMenus oldFrame)) False}
      check "disabled old-frame shortcut retains its stamp rather than raw-key fallback" (remoteBindingInput disabledOldFrame key Nothing==Just (packet original))
      check "replacement frame shortcut stamps new registration" (remoteBindingInput (frameFor replaced) key Nothing==Just (packet replacement))
      (_,queued)<-menuEffects host (\_ _->error "bound replacement missed host") chosen actions
      let document current=do
            next<-tickMenus host (\desktop _->pure (False,desktop)) current
            if activeDocument next/=Nothing then pure next else threadDelay 1000 >> document next
      opened<-timeout 5000000 (document queued) >>= maybe (error "bound replacement callback did not finish") pure
      check "replacement chord invokes actual typed callback" (maybe False (T.isInfixOf "Independent extension" . contents . documentBuffer) (activeDocument opened))

temporary :: IO FilePath
temporary=do
  directory<-getTemporaryDirectory
  (path,handle)<-openTempFile directory "hide-runtime-bindings"
  hClose handle
  removeFile path
  createDirectory path
  pure path
