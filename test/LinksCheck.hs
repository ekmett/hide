-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : LinksCheck
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings

module LinksCheck (checks) where
import qualified Codec.Picture as Picture
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text.Encoding as TE
import SourceWindowFixture (sourceFixtureBuffer)
import Control.Exception (bracket)
import Control.Monad (unless,forM,forM_)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import Data.List (findIndex)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Graphics.Vty as V
import System.Directory
import System.Environment (lookupEnv,setEnv,unsetEnv)
import System.FilePath
import System.IO
import Hide.Buffer
import Hide.Commands (configuredBindings)
import Hide.Window (nativeMenuShortcut)
import Hide.Conversation (renderReply)
import Hide.GuestAccess
import Hide.Links
import Hide.Model
import qualified Hide.Protocol as Protocol
import Hide.Syntax (Style(LinkStyle,Literal,Plain),linkSpans,styledContents,styledText)

checks :: IO ()
checks=bracket temporary removePathForcibly $ \root->do
  createDirectory (root </> "docs")
  writeFile (root </> "README.md") "# Project\n\nRead [Installation](docs/install.md).\n"
  writeFile (root </> "docs" </> "install.md") "# Installation\n\n[Home](../README.md)\n\n## Linux fonts\n\nInstall fonts.\n"
  let d=(initialDesktop (80,25)) {defaultDirectory=Just root}
      check label ok=unless ok (error label)
      field key=parseMaybe (withObject "packet" (.: key))
      doc state=maybe (error "missing document") id (activeDocument state)
      text=contents.documentBuffer.doc
  (help,packet)<-followLink True d (Just (root </> "README.md")) ""
  check "Markdown opens inside editor" (packet==Nothing && "Installation" `T.isInfixOf` text help && not ("docs/install.md" `T.isInfixOf` text help))
  check "help retains clickable target and source base" (documentMarkdownPath (doc help)==Just (root </> "README.md") && map (\(_,_,u)->u) (documentLinks (doc help))==["docs/install.md"])
  (installation,_)<-followLink True help (documentMarkdownPath (doc help)) "docs/install.md#linux-fonts"
  check "relative doc and anchor navigation" (documentMarkdownPath (doc installation)==Just (root </> "docs" </> "install.md") && maybe False ((>0).scrollRow) (activeWindow installation))
  (home,_)<-followLink True installation (documentMarkdownPath (doc installation)) "../README.md"
  check "nested link resolves against current document" (documentMarkdownPath (doc home)==Just (root </> "README.md"))
  bracket (lookupEnv "hide_datadir" <* setEnv "hide_datadir" root)
    (maybe (unsetEnv "hide_datadir") (setEnv "hide_datadir")) $ \_->do
      let guide="docs/hits.md"
          longPrefix="This introduction deliberately wraps across a tiny viewport before "
          raw=["Preamble.","","Headingless match.","","# Repeated","","A repeated match.","",
            "A middle paragraph.","","A repeated match.","",longPrefix++"the narrow target."]
          hits=[helpSearchTarget guide 3 0 Nothing,
            helpSearchTarget guide 7 0 (Just (5,"Repeated")),
            helpSearchTarget guide 11 0 (Just (5,"Repeated")),
            helpSearchTarget guide 13 (length longPrefix) (Just (5,"Repeated"))]
          query=concat [styledText (LinkStyle target Literal) ("hits.md:"<>T.pack (show line))<>
            styledText Plain "\n\n" | (line,target)<-zip ([3,7,11,13]::[Int]) hits]
          narrow=(initialDesktop (24,12)) {defaultDirectory=Just root}
          row state=scrollRow <$> activeWindow state
          topText state=case row state of
            Just first->T.unwords [bufferLineAt (documentBuffer (doc state)) n | n<-[first,first+1]]
            Nothing->""
      writeFile (root </> guide) (unlines raw)
      preparedHits<-prepareHelpSearchResults 20 root query
      let (results,_)=applyLink preparedHits narrow
          (selected,_)=handleEvent (V.EvKey (V.KChar '\t') []) results
      matches<-forM hits $ \target->fst <$> followLink True narrow (documentMarkdownPath (doc results)) target
      case matches of
        [headingless,firstHit,secondHit,wrapped]->do
          check "headingless Help search skips the opening paragraph"
            (maybe False (>0) (row headingless) && "Headingless match." `T.isInfixOf` topText headingless)
          check "two hits under one heading reach distinct matching rows"
            (row firstHit<row secondHit && all (T.isInfixOf "A repeated match." . topText) [firstHit,secondHit])
          check "narrow Help search jumps to the wrapped match, not the start of its paragraph"
            (row secondHit<row wrapped && "the narrow target." `T.isInfixOf` topText wrapped)
        _->error "Expected four Help search hits"
      case snd (handleEvent (V.EvKey V.KEnter []) selected) of
        [FollowLink origin target]->do
          (hit,_)<-followEditorLink True selected origin target
          let (back,_)=runCommand HelpBack hit
          check "Help search Back restores the selected hit"
            ((selection <$> activeWindow back)==(selection <$> activeWindow selected))
        _->error "Expected the selected Help search link"
      let refused origin target=do
            (state,reply)<-followLink True narrow origin target
            pure (reply==Nothing && activeDocument state==Nothing)
      refusedOrdinary<-refused (Just (root </> "README.md")) (helpSearchTarget guide 3 0 Nothing)
      refusedTraversal<-refused (documentMarkdownPath (doc results)) "hide-doc:docs/%2e%2e/README.md#L1:0"
      refusedExternal<-refused (documentMarkdownPath (doc results)) "https://example.test/"
      check "synthetic Help targets are confined to search results and the bundled corpus"
        (refusedOrdinary && refusedTraversal && refusedExternal)
  let a=case documentLinks (doc help) of (start,_,_):_->start; []->error "missing link"
      (row,col)=bufferLineColumn (documentBuffer (doc help)) a
      w=maybe (error "window") id (activeWindow help)
      x=left (bounds w)+1+col; y=top (bounds w)+1+row
      (pressed,startEffects)=handleEvent (V.EvMouseDown x y V.BLeft []) help
      (_,clickEffects)=handleEvent (V.EvMouseUp x y (Just V.BLeft)) pressed
      (dragged,_)=handleEvent (V.EvMouseDown (x+2) y V.BLeft []) pressed
      (_,dragEffects)=handleEvent (V.EvMouseUp (x+2) y (Just V.BLeft)) dragged
      (menu,_)=handleEvent (V.EvMouseDown x y V.BRight []) help
  check "click activates on release, drag remains selection" (null startEffects && (case clickEffects of [FollowLink origin@HelpLink{} "docs/install.md"]->linkOriginCurrent help origin; _->False) && null dragEffects)
  check "context menu offers linked target" (case contextKind menu of LinkContext (OpenLink _ "docs/install.md")->True; _->False)
  let keyboardPath=root </> "keyboard.md"
      keyboardText="[First](docs/install.md)\n\n"<>T.replicate 70 "A paragraph between links.\n\n"<>
        "[Last](docs/install.md#linux-fonts)\n"
  prepared<-prepareMarkdown 76 keyboardPath "" keyboardText
  let (keyboardHelp,_)=applyLink prepared d
      noLinkScan=modifyHelpDoc (\value->value {documentLinks=error "Keyboard Help scanned unindexed link ranges"}) keyboardHelp
      modifyHelpDoc f state=case activeWindow state >>= bufferId of
        Just ident->state {buffers=M.adjust f ident (buffers state)}
        Nothing->state
      tab=V.EvKey (V.KChar '\t') []
      enter=V.EvKey V.KEnter []
      (firstLink,firstEffects)=handleEvent tab noLinkScan
      (lastLink,lastEffects)=handleEvent tab firstLink
      (backToFirst,backEffects)=Protocol.applyInput (Protocol.Key "Tab" [V.MShift]) lastLink
      (backWrap,_)=handleEvent (V.EvKey V.KBackTab []) firstLink
      (forwardWrap,_)=handleEvent tab lastLink
      firstOffset=case documentLinks (doc keyboardHelp) of (start,_,_):_->Just start; _->Nothing
      caretAt state=caret . selection <$> activeWindow state
      offscreen state=maybe False ((>0) . scrollRow) (activeWindow state)
      openedLink state=snd (handleEvent enter state)
  check "Tab finds the first Help link without opening it or scanning link ranges"
    (null firstEffects && caretAt firstLink==firstOffset &&
      (case openedLink firstLink of [FollowLink _ "docs/install.md"]->True; _->False))
  check "Tab reveals an offscreen Help link and both Shift+Tab forms navigate"
    (null lastEffects && offscreen lastLink &&
      (case openedLink lastLink of [FollowLink _ "docs/install.md#linux-fonts"]->True; _->False) &&
      null backEffects && caretAt backToFirst==caretAt firstLink && caretAt backWrap==caretAt lastLink &&
      caretAt forwardWrap==caretAt firstLink)
  wrapped<-prepareMarkdown 5 keyboardPath "" "[first link](same) [next link](same)"
  let (wrappedHelp,_)=applyLink wrapped d
      (wrappedFirst,_)=handleEvent tab wrappedHelp
      (wrappedNext,_)=handleEvent tab wrappedFirst
      (wrappedAgain,_)=handleEvent tab wrappedNext
      selected state=selection <$> activeWindow state
  check "Help treats each wrapped multiword link as one Tab stop even when destinations match"
    (selected wrappedFirst==Just (Selection 10 0) &&
      selected wrappedNext==Just (Selection 20 11) &&
      selected wrappedAgain==selected wrappedFirst)
  case openedLink lastLink of
    [FollowLink origin target]->do
      check "Enter captures the current Help document and attachment"
        (linkOriginCurrent lastLink origin && linkOriginPath origin==Just keyboardPath &&
          not (linkOriginCurrent (closeActive lastLink) origin) &&
          not (linkOriginCurrent lastLink {sessionAttachment=sessionAttachment lastLink+1} origin))
      let differentFocus=addDocument Nothing (newBuffer "source") lastLink
          (replaced,_)=applyLink prepared lastLink
      check "Closed, replaced, or background Help cannot open a pending keyboard link"
        (not (linkOriginCurrent replaced origin) && not (linkOriginCurrent differentFocus origin))
      let original=modifyActive (\window->window {scrollColumn=3}) lastLink
          backKey=V.EvKey V.KLeft [V.MAlt]
          snapshot state=(\window->(selection window,scrollRow window,scrollColumn window)) <$> activeWindow state
      (jumped,_)<-followEditorLink True original origin target
      check "Keyboard Enter uses relative documentation and fragment navigation"
        (documentMarkdownPath (doc jumped)==Just (root </> "docs" </> "install.md") && offscreen jumped)
      let (back,effects)=handleEvent backKey jumped
          restored state=documentMarkdownPath (doc state)==Just keyboardPath && snapshot state==snapshot original
          pending=helpLinkOrigin jumped <$> focusedHelp jumped
          helpSlot=maybe (error "Help menu is missing") id (findIndex (\(title,_,_)->title=="Help") menus)
          backRow=maybe (error "Help Back menu row is missing") id
            (findIndex (\(MenuItem _ _ command)->command==HelpBack) (menuItemsFor jumped helpSlot))
          helpMenu=(helpSlot,backRow)
          (menuBack,menuEffects)=handleEvent enter jumped {menu=Just helpMenu}
          (underMenu,_)=handleEvent backKey jumped {menu=Just helpMenu}
          (underDialog,_)=handleEvent backKey (message "Message" [] jumped)
          (underContext,_)=handleEvent backKey (openContext (LinkContext (OpenLink origin target)) 1 1 jumped)
          (contentsAgain,_)=applyLink prepared jumped
          (reopened,_)=applyLink prepared (closeActive jumped)
          source=addDocument Nothing (newBuffer "abc def") jumped
          sourceWithoutHistory=source {helpHistory=helpHistory d}
          positionAfter command state=snapshot (fst (handleEvent command state))
      check "Back restores the precise Help selection and scroll position" (restored back && null effects)
      check "Help Back menu restores the same page" (restored menuBack && null menuEffects)
      check "Back invalidates queued links from both replaced Help publications"
        (not (linkOriginCurrent back origin) && maybe False (not . linkOriginCurrent back) pending)
      check "Back does not run under menus, dialogs, or context menus"
        (all ((==documentMarkdownPath (doc jumped)) . documentMarkdownPath . doc) [underMenu,underDialog,underContext])
      check "Fresh Contents and reopened Help have no Back history"
        (all (not . (`commandEnabled` HelpBack)) [contentsAgain,reopened])
      check "Back chord preserves ordinary source handling"
        (positionAfter backKey source==positionAfter backKey sourceWithoutHistory)
      forM_ [("terminal",False,Nothing),("graphical",False,Just 1),("macos",True,Just 1)] $ \(profile,mac,video)->do
        let configuration chords=M.singleton profile (M.singleton "help" (M.singleton "hide.help.back" chords))
            maps config=either (error . T.unpack) id (configuredBindings [] config)
            frontend state config=state {nativeMac=mac,videoMode=video,keyBindings=maps config}
            stock=frontend jumped M.empty
            custom=frontend jumped (configuration ["F11"])
            disabled=frontend jumped (configuration [])
            rebound=frontend jumped (M.singleton profile (M.singleton "help"
              (M.fromList [("hide.help.back",["F11"]),("hide.cursor.left",["Left","Alt+Left"])])))
            ordinary=frontend source M.empty
            applyKey chord mods=fst . Protocol.applyInput (Protocol.Key chord mods)
            backCaption state=[menuShortcut state item | item@(MenuItem _ _ HelpBack)<-menuItemsFor state helpSlot]
            stillAtDestination state=documentMarkdownPath (doc state)==documentMarkdownPath (doc jumped)
        check "Help shortcuts use the active platform's map"
          (lookup "Alt+Left" (focusedBindingChords stock)==Just "hide.help.back" &&
            restored (applyKey "ArrowLeft" [V.MAlt] stock) &&
            boundKeyCommand V.KLeft [V.MAlt] ordinary==Just (CursorLeft False))
        check "Remapped Help Back uses its new chord and menu caption"
          (lookup "F11" (focusedBindingChords custom)==Just "hide.help.back" &&
            backCaption custom==["F11"] && restored (applyKey "F11" [] custom) &&
            stillAtDestination (applyKey "ArrowLeft" [V.MAlt] custom) &&
            boundKeyCommand V.KLeft [V.MAlt] rebound==Just (CursorLeft False) &&
            stillAtDestination (applyKey "ArrowLeft" [V.MAlt] rebound))
        check "Unbinding Help Back removes the accelerator, leaving its menu command"
          (backCaption disabled==[""] && stillAtDestination (applyKey "ArrowLeft" [V.MAlt] disabled) &&
            restored (fst (Protocol.applyInput (Protocol.MenuCommand HelpBack) disabled)))
        if mac then check "Cocoa's Help Back accelerator follows the focused map"
          (nativeMenuShortcut stock HelpBack==("\xf702",4) &&
            nativeMenuShortcut custom HelpBack==("\xf70e",0) &&
            nativeMenuShortcut disabled HelpBack==("",0) &&
            nativeMenuShortcut ordinary HelpBack==("",0))
        else pure ()
      let originalPrivate=modifyHelpDoc (\value->value {documentPrivate=True}) original
      (privateHistory,_)<-followEditorLink True originalPrivate origin target
      guestBack<-Protocol.applyGuestInput (Protocol.Key "ArrowLeft" [V.MAlt]) privateHistory
      check "Guest Back cannot restore a private Help page" (case guestBack of Left _->True; _->False)
      case pending of
        Just current->do
          (failed,_)<-followEditorLink True jumped current "missing.md"
          check "Failed links leave history and the current page alone"
            (snapshot failed==snapshot jumped && restored (fst (handleEvent backKey failed)))
          let next state=case focusedHelp state of
                Just focus->fst (applyEditorLink (helpLinkOrigin state focus) prepared state)
                Nothing->error "Missing focused Help"
              navigated=foldr (.) id (replicate 6 next) jumped
              afterFour=foldr (.) id (replicate 4 (fst . handleEvent backKey)) navigated
          check "Help Back keeps only four prepared pages"
            (commandEnabled navigated HelpBack && not (commandEnabled afterFour HelpBack))
        Nothing->error "Missing Help origin after navigation"
    _->error "Keyboard Help did not capture a scoped link"
  guest<-Protocol.applyGuestInput (Protocol.Key "Enter" []) firstLink
  check "Guest Enter cannot open a Help link" (case guest of Left _->True; _->False)
  let edited=fst (handleEvent enter (fst (handleEvent tab (addDocument Nothing (newBuffer "") d))))
  check "Tab and Enter retain their editable-source behavior" (text edited=="  \n")
  let chat=help {buffers=M.adjust (\value->value {documentLabel=Just "Conversation"}) (sourceFixtureBuffer w) (buffers help)}
      hiddenAt=top (composerRect chat w)
      hidden=chat {buffers=M.adjust (\value->value {documentBuffer=newBuffer (T.replicate 50 "link\n"),documentLinks=[(0,249,"https://example.com/")]}) (sourceFixtureBuffer w) (buffers chat)}
  check "composer cannot follow transcript links hidden beneath it" (linkAt x hiddenAt hidden==Nothing)
  forM_ [12,40,100] $ \width->forM_ [False,True] $ \outgoing->do
    let styled=renderReply True width outgoing "Some [wide 界 label](https://example.com/path) text."
        spans=linkSpans styled
        labels=T.concat [T.take (b-a') (T.drop a' (styledContents styled)) | (a',b,_)<-spans]
    check "chat links survive wrapping and right/left alignment" (not (null spans) && all (\(_,_,url)->url=="https://example.com/path") spans && "界" `T.isInfixOf` labels && not ("http" `T.isInfixOf` labels))
  (_,url)<-followLink True d Nothing "https://example.com/a?b=1&c=2"
  check "URL packet goes to frontend" ((url >>= field "url") == Just ("https://example.com/a?b=1&c=2"::T.Text))
  BS.writeFile (root </> "picture.png") (BS.pack [137,80,78,71])
  (_,picture)<-followLink True d (Just (root </> "picture.png")) ""
  check "image packet carries bounded bytes, not server path" ((picture >>= field "mime") == Just ("image/png"::T.Text) && (picture >>= field "data") == Just ("iVBORw=="::T.Text))
  let jpeg=BL.toStrict (Picture.encodeJpegAtQuality 95 (Picture.generateImage (\_ _->Picture.PixelYCbCr8 140 90 210) 5 3))
  forM_ ["photograph.bin","misnamed.png","misnamed.md"] $ \name->do
    BS.writeFile (root </> name) jpeg
    (_,resource)<-followLink True d (Just (root </> name)) ""
    check "external image MIME follows the signature and preserves encoded source"
      ((resource >>= field "mime")==Just ("image/jpeg"::T.Text) && (resource >>= field "data")==Just (TE.decodeUtf8 (B64.encode jpeg)))
  forM_ ["javascript:alert(1)","data:text/html,test","https://", "https://example.com/\n"] $ \urlText->do
    check "unsafe URL rejected" (not (validWebURL urlText))
    result<-openResource (object ["url" .= (urlText::T.Text)])
    check "client rejects unsafe open without invoking OS" (either (const True) (const False) result)
  check "agent input cannot launch browser outside tool permissions" (not (guestCommandAllowed (OpenLink (SourceLink Nothing) "https://example.com")) && not (guestEffectsAllowed [FollowLink (SourceLink Nothing) "https://example.com"]))
  putStrLn "Links checks passed"
  where
    temporary=do
      base<-getTemporaryDirectory
      (path,h)<-openTempFile base "thc-links-check"
      hClose h; removeFile path; createDirectory path
      canonicalizePath path
