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
import Control.Monad (unless,forM_)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Graphics.Vty as V
import System.Directory
import System.FilePath
import System.IO
import Hide.Buffer
import Hide.Conversation (renderReply)
import Hide.GuestAccess
import Hide.Links
import Hide.Model
import qualified Hide.Protocol as Protocol
import Hide.Syntax (linkSpans,styledContents)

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
  let a=case documentLinks (doc help) of (start,_,_):_->start; []->error "missing link"
      (row,col)=bufferLineColumn (documentBuffer (doc help)) a
      w=maybe (error "window") id (activeWindow help)
      x=left (bounds w)+1+col; y=top (bounds w)+1+row
      (pressed,startEffects)=handleEvent (V.EvMouseDown x y V.BLeft []) help
      (_,clickEffects)=handleEvent (V.EvMouseUp x y (Just V.BLeft)) pressed
      (dragged,_)=handleEvent (V.EvMouseDown (x+2) y V.BLeft []) pressed
      (_,dragEffects)=handleEvent (V.EvMouseUp (x+2) y (Just V.BLeft)) dragged
      (menu,_)=handleEvent (V.EvMouseDown x y V.BRight []) help
  check "click activates on release, drag remains selection" (null startEffects && clickEffects==[FollowLink (SourceLink (Just (root </> "README.md"))) "docs/install.md"] && null dragEffects)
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
      (jumped,_)<-followLink True lastLink (linkOriginPath origin) target
      check "Keyboard Enter uses relative documentation and fragment navigation"
        (documentMarkdownPath (doc jumped)==Just (root </> "docs" </> "install.md") && offscreen jumped)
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
