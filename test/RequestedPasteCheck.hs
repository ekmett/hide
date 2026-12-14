-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : RequestedPasteCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module RequestedPasteCheck (checks) where

import EditorFixture (withEditorFixture,withAutocompleteFixture)
import Control.Monad (unless,forM_)
import Data.Aeson (object,toJSON,(.=))
import Data.Aeson.Types (parseEither)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import qualified Data.Text as T
import qualified Graphics.Vty as V
import Hide.Buffer
import Hide.Model
import qualified Hide.Protocol as P
import Hide.RequestedPaste

checks :: IO ()
checks=do
  requests<-newRequestedPaste
  let source=addDocument Nothing (newBuffer "source") (initialDesktop (80,25)) {browserFrontend=True}
      dg=Dialog "Rename" Information [SelectedInput "Name" "old" (Selection 0 3)] 0 ["OK","Cancel"] []
      opened=source {dialog=Just dg}
      check name ok=unless ok (fail name)
      token d=do
        let (next,effects)=P.applyInput (P.BrowserCommand Paste) d
        check "Production named Paste requests a clipboard read" (ReadBrowserClipboard `elem` effects)
        fromJust <$> requestPaste requests next
      unchanged d=check "Expired requested paste cannot mutate source or dialog" (activeText d=="source" && dialog d==Nothing)
      stale d lost restored=do
        receipt<-token d
        refreshClipboardTargets requests lost
        (arrived,_)<-applyRequestedPaste requests receipt "CLIPBOARD" restored
        check "Input lifetime cannot revive after an intermediate transition" (activeText arrived==activeText restored && fmap fields (dialog arrived)==fmap fields (dialog restored))
  receipt<-token opened
  let closed=fst (handleEvent (V.EvKey V.KEsc []) opened)
  refreshClipboardTargets requests closed
  (arrived,_)<-applyRequestedPaste requests receipt "CLIPBOARD" closed
  unchanged arrived -- Original production RED: this previously wrote CLIPBOARDsource.
  stale opened closed opened -- Reuse the SAME immutable dialog value after close.
  let edited=fst (handleEvent (V.EvKey (V.KChar 'x') []) opened)
      selected=fst (handleEvent (V.EvKey V.KRight []) opened)
  stale opened edited opened
  stale opened selected opened
  let split=fst (runCommand SplitVertical source)
      first=windowId (case windows split of firstWindow:_->firstWindow; []->error "paste split window missing"); last'=windowId (last (windows split))
      focused=focusWindow first split
  stale focused (focusWindow last' split) focused
  let bid=fromJust (bufferId (fromJust (activeWindow source)))
      replacement=source {buffers=M.adjust (\doc->doc {documentBuffer=newBuffer "equal revision replacement"}) bid (buffers source)}
  stale source replacement source
  accepted<-token opened
  -- The actual pointer-move path leaves the immutable dialog untouched.
  let hover=fst (P.applyInput (P.Mouse "move" (-1) (-1) 0 0 []) opened)
  refreshClipboardTargets requests hover
  (pasted,_)<-applyRequestedPaste requests accepted "accepted" hover
  check "Matching requested paste reaches the selected field without touching source" (activeText pasted=="source" && case fields <$> dialog pasted of Just [SelectedInput _ "accepted" _]->True; _->False)
  (duplicate,_)<-applyRequestedPaste requests accepted "duplicate" pasted
  check "Accepted reply is consumed once" (fmap fields (dialog duplicate)==fmap fields (dialog pasted))
  old<-token source
  newer<-token source
  (oldReply,_)<-applyRequestedPaste requests old "old" source
  (newReply,_)<-applyRequestedPaste requests newer "new" oldReply
  check "Old reply cannot consume a newer pending receipt" (activeText newReply=="newsource")
  cancelled<-token source
  cancelClipboardTargets requests
  (reconnected,_)<-applyRequestedPaste requests cancelled "stale" source
  check "Disconnected receipt cannot survive a new attachment" (activeText reconnected=="source")
  let wire=object ["type" .= ("paste-reply"::T.Text),"request" .= newer,"text" .= ("requested"::T.Text)]
  check "Requested reply parses distinctly and pure input fails closed" (parseEither P.parseInput wire==Right (P.PasteReply newer "requested") && activeText (fst (P.applyInput (P.PasteReply newer "requested") source))=="source")
  denied<-P.applyGuestInput (P.PasteReply newer "spoof") opened {dialog=Just dg {purpose=PermissionDialog "fixture"}}
  check "Guest cannot use an observed receipt for a human form" (case denied of Left _->True; _->False)
  forM_ ["",T.replicate 48 "G",T.replicate 49 "a"] $ \bad->check "Malformed request identity is rejected" (case parseEither P.parseInput (object ["type" .= ("paste-reply"::T.Text),"request" .= bad,"text" .= ("x"::T.Text)]) of Left _->True; _->False)
  check "Native/TUI requested replies use the parsed stamped schema" (P.clipboardReplyInput newer "requested"==Just wire && P.clipboardReplyInput "bad" "requested"==Nothing)
  check "Ordinary paste stays ordinary" (activeText (fst (P.applyInput (P.Paste "direct") source))=="directsource")
  let select first last'=modifyActive (\w->w {selection=Selection first last'})
      cutSource=select 0 3 source
      another=select 0 3 (addDocument Nothing (newBuffer "source") cutSource)
  cutReceipt<-fromJust <$> offerNativeCut requests cutSource cutSource
  stableReceipt<-offerNativeCut requests cutSource cutSource
  check "Unchanged cut selection retains its receipt" (stableReceipt==Just cutReceipt)
  (refused,_)<-applyNativeCut requests cutReceipt another
  check "Identical text in another buffer cannot authorize Cut" (activeText refused=="source")
  let cutWindow=fromJust (activeWindow cutSource)
      anotherWindow=fromJust (activeWindow another)
      tabbed=groupWindows (windowId anotherWindow) (windowId cutWindow) another
  hiddenReceipt<-fromJust <$> offerNativeCut requests cutSource cutSource
  (hiddenCut,_)<-applyNativeCut requests hiddenReceipt tabbed
  check "A hidden tab cannot authorize Cut in the selected tab"
    (not (windowVisible tabbed cutWindow) && activeText hiddenCut=="source")
  let maskedCut=cutSource {streamerMode=True,buffers=M.adjust (\doc->doc {documentPrivate=True}) bid (buffers cutSource)}
  privateReceipt<-offerNativeCut requests maskedCut maskedCut
  check "A source masked by Streamer mode offers no native Cut" (privateReceipt==Nothing)
  refusedOffer<-offerNativeCut requests cutSource another
  check "A frame from another buffer cannot publish cut authority" (refusedOffer==Nothing)
  resumedReceipt<-fromJust <$> offerNativeCut requests cutSource cutSource
  refreshClipboardTargets requests (select 1 4 cutSource)
  (oldCut,_)<-applyNativeCut requests resumedReceipt cutSource
  check "Returning to the old range cannot revive Cut" (activeText oldCut=="source")
  oneCut<-fromJust <$> offerNativeCut requests cutSource cutSource
  (removed,cutEffects)<-applyNativeCut requests oneCut cutSource
  check "Native Cut applies the copied selection without a clipboard rewrite"
    (activeText removed=="rce" && clipboard removed=="sou" && null cutEffects)
  (repeatCut,_)<-applyNativeCut requests oneCut cutSource
  check "A consumed Cut cannot replay even against the original selection" (activeText repeatCut=="source")
  oldAttachment<-fromJust <$> offerNativeCut requests cutSource cutSource
  let attached=cutSource {sessionAttachment=sessionAttachment cutSource+1}
  (wrongAttachment,_)<-applyNativeCut requests oldAttachment attached
  check "A Cut is bound to its display attachment" (activeText wrongAttachment=="source")
  newCut<-fromJust <$> offerNativeCut requests cutSource cutSource
  cancelClipboardTargets requests
  (replayedCut,_)<-applyNativeCut requests newCut cutSource
  check "An unacknowledged Cut cannot replay across an attachment" (activeText replayedCut=="source")
  let cutWire=object ["type" .= ("native-cut"::T.Text),"receipt" .= newCut]
  check "Native Cut wire input cannot apply outside its serialized clipboard owner"
    (parseEither P.parseInput cutWire==Right (P.NativeCut newCut) && activeText (fst (P.applyInput (P.NativeCut newCut) cutSource))=="source")
  deniedCut<-P.applyGuestInput (P.NativeCut newCut) cutSource
  check "Guest cannot apply a native Cut receipt" (case deniedCut of Left _->True; _->False)
  let preview d=lookup "selection" (P.frameMetadata "." d)
      hexSource=select 0 1 (addDocument Nothing (newByteBuffer "AB") source)
      area=Dialog "Text" Information [TextArea "Note" True (newBuffer "note") (Selection 0 2) 0 0] 0 ["OK"] []
      dialogCut=source {dialog=Just area}
  hexReceipt<-fromJust <$> offerNativeCut requests hexSource hexSource
  (hexCut,_)<-applyNativeCut requests hexReceipt hexSource
  check "Hex Cut copies the same formatted byte as the frame and removes that byte"
    (preview hexSource==Just (toJSON (clipboard hexCut)) && activeText hexCut=="B" && clipboard hexCut=="41")
  areaReceipt<-fromJust <$> offerNativeCut requests dialogCut dialogCut
  (areaCut,_)<-applyNativeCut requests areaReceipt dialogCut
  check "Native Cut keeps the existing editable text area representation"
    (preview dialogCut==Just (toJSON (clipboard areaCut)) && clipboard areaCut=="no" &&
      (case fields <$> dialog areaCut of Just [TextArea _ _ b _ _ _]->contents b=="te"; _->False))
  unpublishedField<-offerNativeCut requests opened opened
  check "A selected single-line input does not gain a clipboard preview or receipt"
    (unpublishedField==Nothing && preview opened==Just (toJSON (""::T.Text)))
  let poisoned=source {buffers=M.adjust (\doc->doc {documentBuffer=(documentBuffer doc) {undoStack=error "Paste snapshot forced Undo"}}) bid (buffers source)}
  _<-token poisoned
  refreshClipboardTargets requests poisoned
  -- PTY output replacement does not replace its paste recipient.
  let terminal=addReadOnly "Terminal test" "old output" (initialDesktop (80,25)) {browserFrontend=True}
  terminalToken<-token terminal
  let output=terminal {buffers=M.map (\doc->doc {documentBuffer=newBuffer "new output"}) (buffers terminal)}
  refreshClipboardTargets requests output
  (_,effects)<-applyRequestedPaste requests terminalToken "terminal input" output
  check "PTY output does not expire requested input" (effects==[ServiceAction "terminal-input" ["test","terminal input"]])
  withEditorFixture "" source $ \mounted->do
    let chat=setComposerInput (newBuffer "draft") (Selection 5 5) True mounted
        cutDraft=setComposerInput (composerBuffer chat) (Selection 1 4) True chat
    cutDraftReceipt<-fromJust <$> offerNativeCut requests cutDraft cutDraft
    (trimmedDraft,_)<-applyNativeCut requests cutDraftReceipt cutDraft
    check "Focused composer Cut copies exactly its published draft selection"
      (preview cutDraft==Just (toJSON (clipboard trimmedDraft)) &&
        clipboard trimmedDraft=="raf" && contents (composerBuffer trimmedDraft)=="dt")
    let questionBody=fromJust (conversationBodySnapshot "" chat)
        installQuestion view=case conversationBody view of
          InstalledBody ref _->view {conversationBody=InstalledBody ref
            (Just (BodyControlReceipt questionBody 1 (wideSectionTitles chat) Nothing (HostBodyControls (Just 1) Nothing Nothing [])))}
          _->error "Missing native question Cut fixture body"
        answer=chat {chatQuestion=Just (ChatQuestion 1 "Answer?" [] Nothing (newBuffer "reply") (Selection 0 2) True),
          conversationViews=M.adjust installQuestion "" (conversationViews chat)}
    answerReceipt<-fromJust <$> offerNativeCut requests answer answer
    (trimmedAnswer,_)<-applyNativeCut requests answerReceipt answer
    check "Native Cut edits the exact inline answer without editing its composer draft"
      (preview answer==Just (toJSON (clipboard trimmedAnswer)) && clipboard trimmedAnswer=="re" &&
        fmap (contents . questionBuffer) (chatQuestion trimmedAnswer)==Just "ply" && contents (composerBuffer trimmedAnswer)=="draft")
    matching<-token chat
    refreshClipboardTargets requests chat
    (inserted,_)<-applyRequestedPaste requests matching " accepted" chat
    check "a matching requested reply edits only its actual host-owned draft"
      (contents (composerBuffer inserted)=="draft accepted" && activeText inserted==activeText chat)
    leaving<-token chat
    refreshClipboardTargets requests source
    (returned,_)<-applyRequestedPaste requests leaving "stale" chat
    check "returning to the same draft cannot revive a clipboard receipt"
      (revision (composerBuffer returned)==revision (composerBuffer chat) && composerSelection returned==composerSelection chat)
    editedDraft<-token chat
    refreshClipboardTargets requests (setComposerInput (replaceSelection (Selection 0 0) "x" (composerBuffer chat)) (Selection 5 5) True chat)
    (restoredDraft,_)<-applyRequestedPaste requests editedDraft "stale" chat
    check "restoring an old immutable draft after an edit cannot revive requested input"
      (revision (composerBuffer restoredDraft)==revision (composerBuffer chat))
    replacedFrame<-token chat
    -- A newly prepared frame for the same named target receives distinct opaque
    -- editor ownership, even when its input tree and selection are transferred.
    withEditorFixture "" chat $ \newFrame->do
      let replacementFrame=setComposerInput (composerBuffer chat) (composerSelection chat) True newFrame
      refreshClipboardTargets requests replacementFrame
      (obsolete,_)<-applyRequestedPaste requests replacedFrame "stale" chat
      check "a replacement editor attachment cannot preserve a prior clipboard receipt"
        (activeEditorMount replacementFrame/=activeEditorMount chat && revision (composerBuffer obsolete)==revision (composerBuffer chat))
    let poisonDraft=(composerBuffer chat) {undoStack=error "editor paste receipt forced Undo",saved=error "editor paste receipt forced saved contents"}
        retained=setComposerInput poisonDraft (composerSelection chat) True chat
    _<-token retained
    refreshClipboardTargets requests retained
  withAutocompleteFixture "readable completion trace" source $ \mounted->do
    let hint=setComposerInput (newBuffer "hint") (Selection 4 4) True mounted
        unchangedHint d=contents (composerBuffer d)=="hint" && composerSelection d==Selection 4 4
        cutHint=setComposerInput (composerBuffer hint) (Selection 1 3) True hint
    cutHintReceipt<-fromJust <$> offerNativeCut requests cutHint cutHint
    (trimmedHint,_)<-applyNativeCut requests cutHintReceipt cutHint
    check "Mounted autocomplete text uses its existing plain-text clipboard representation"
      (preview cutHint==Just (toJSON (clipboard trimmedHint)) &&
        clipboard trimmedHint=="in" && contents (composerBuffer trimmedHint)=="ht")
    matching<-token hint
    (inserted,_)<-applyRequestedPaste requests matching "\n    literal hint" hint
    check "hint requested paste uses the ordinary mounted plain-text editor"
      (contents (composerBuffer inserted)=="hint\n    literal hint" && activeText inserted==activeText hint)
    lostFocus<-token hint
    refreshClipboardTargets requests (setComposerInput (composerBuffer hint) (composerSelection hint) False hint)
    (focusedAgain,_)<-applyRequestedPaste requests lostFocus "stale" hint
    check "hint focus departure permanently expires a requested paste" (unchangedHint focusedAgain)
    changedVersion<-token hint
    refreshClipboardTargets requests (setComposerInput (newBuffer "replacement") (composerSelection hint) True hint)
    (restoredHint,_)<-applyRequestedPaste requests changedVersion "stale" hint
    check "hint immutable replacement expires requested paste despite matching numeric revision" (unchangedHint restoredHint)
    oldMount<-token hint
    let closedHint=closeActive hint
    refreshClipboardTargets requests closedHint
    withAutocompleteFixture "replacement completion trace" closedHint $ \replacementHint->do
      let next=setComposerInput (composerBuffer hint) (composerSelection hint) True replacementHint
      (reopened,_)<-applyRequestedPaste requests oldMount "stale" next
      check "hint frame replacement cannot revive requested paste"
        (activeEditorMount next/=activeEditorMount hint && unchangedHint reopened)
  putStrLn "requested paste checks passed"
