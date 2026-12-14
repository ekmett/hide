-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Hide.RequestedPaste
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : GHC2021
--
-- Ephemeral clipboard receipts owned by one serialized frontend session.
-- A matching receipt is consumed before input application. Leaving its immutable
-- input target retires it permanently, even if focus later returns. Nothing here
-- retains a buffer, compares text/Undo, runs a plugin or persists a capability.
module Hide.RequestedPaste
  ( RequestedPaste, newRequestedPaste, requestPaste, applyRequestedPaste
  , refreshClipboardTargets, cancelClipboardTargets, offerNativeCut, applyNativeCut ) where

import Control.Exception (evaluate)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Graphics.Vty as V
import Numeric (showHex)
import System.Mem.StableName (StableName,makeStableName)
import Hide.Buffer (Selection(..),Buffer)
import Hide.BufferView (BufferView)
import Hide.GuestAccess (privateDialogField)
import Hide.Model
import Hide.Plugin.BufferHost (ContentVersion,captureVersion)
import qualified Hide.Plugin.Editor as Editor
import Hide.RemoteEndpoint (randomIdentity)

-- Owner metadata is bounded; immutable payloads are represented only by identities.
data Owner = SourceOwner !Int !Int !BufferView !(Maybe ReviewSelection) !Bool !Bool
  | EditorOwner !Int !Editor.EditorMount !Bool | QuestionOwner !Int !Int
  deriving Eq
data Target = DialogTarget !(StableName Dialog)
  | BufferTarget !Owner !Selection !ContentVersion | TerminalTarget !Int !Text
  | AttachedCutTarget !Int !Bool !Target
  deriving Eq
type ReceiptSlot = IORef (Maybe (Text,Target))
data RequestedPaste = RequestedPaste !ReceiptSlot !ReceiptSlot !Text !(IORef Integer)

-- | Allocate the pending paste and native cut slots for the live host.
newRequestedPaste :: IO RequestedPaste
newRequestedPaste=RequestedPaste <$> newIORef Nothing <*> newIORef Nothing
  <*> (T.pack . take 32 <$> randomIdentity) <*> newIORef 0

-- | Supersede an older request and capture only the actual focused input owner.
-- The nonce uses the existing session identity generator; it is not an authority
-- grant. The owning human transport performs all capture/consumption under its lock.
requestPaste :: RequestedPaste -> Desktop -> IO (Maybe Text)
requestPaste (RequestedPaste ref _ _ _) d=do
  target<-captureTarget d
  case target of
    Nothing->writeIORef ref Nothing >> pure Nothing
    Just value->do
      token<-T.pack <$> randomIdentity
      writeIORef ref (Just (token,value))
      pure (Just token)

-- | Validate only while a read is pending, after each owner transition. Expiration
-- is irreversible: an away/back or close/reopen sequence cannot revive a receipt.
refreshClipboardTargets :: RequestedPaste -> Desktop -> IO ()
refreshClipboardTargets (RequestedPaste paste cut _ _) d=do
  refreshTarget paste (captureTarget d)
  refreshTarget cut (captureCutTarget d)

refreshTarget :: ReceiptSlot -> IO (Maybe Target) -> IO ()
refreshTarget ref capture=do
  pending<-readIORef ref
  case pending of
    Nothing->pure ()
    Just (_,expected)->do
      current<-capture
      if current==Just expected then pure () else writeIORef ref Nothing

-- | Disconnect/reattach and teardown retire reads; none survive recovery.
cancelClipboardTargets :: RequestedPaste -> IO ()
cancelClipboardTargets (RequestedPaste paste cut _ _)=do
  writeIORef paste Nothing
  writeIORef cut Nothing

-- | Consume a matching receipt at most once before applying ordinary paste input.
-- An older or duplicate token cannot consume a newer request. The caller has
-- already attributed this reply to the human transport, never to a guest batch.
applyRequestedPaste :: RequestedPaste -> Text -> Text -> Desktop -> IO (Desktop,[Effect])
applyRequestedPaste (RequestedPaste ref _ _ _) token text d=do
  accepted<-consumeReceipt ref token (captureTarget d)
  pure (if accepted then handleEvent (V.EvPaste (TE.encodeUtf8 text)) d else (d,[]))

-- | Advertise only a cut target that still matches the exact rendered snapshot.
-- The caller serializes this against the current host, including other inputs.
offerNativeCut :: RequestedPaste -> Desktop -> Desktop -> IO (Maybe Text)
offerNativeCut (RequestedPaste _ ref namespace serial) rendered current
  | sessionAttachment rendered/=sessionAttachment current=pure Nothing
  | otherwise=do
      offered<-captureCutTarget rendered
      live<-captureCutTarget current
      case offered of
        Just exact | live==offered->do
          previous<-readIORef ref
          case previous of
            Just (token,target) | target==exact->pure (Just token)
            _->do
              next<-atomicModifyIORef' serial (\n->let next=n+1 in (next,next))
              let suffix=T.pack (showHex next "")
                  token=namespace<>T.justifyRight 16 '0' suffix
              writeIORef ref (Just (token,exact))
              pure (Just token)
        _->pure Nothing

-- | Native cut has already written the preview during its clipboard event.
-- Retain the ordinary editor clipboard, with no second system clipboard write.
applyNativeCut :: RequestedPaste -> Text -> Desktop -> IO (Desktop,[Effect])
applyNativeCut (RequestedPaste _ ref _ _) token d=do
  accepted<-consumeReceipt ref token (captureCutTarget d)
  let (updated,effects)=runCommand Cut d {browserFrontend=False}
  pure $ if accepted && null effects && fst (clipboardExport updated)/=fst (clipboardExport d)
    then (updated {browserFrontend=browserFrontend d},[])
    else (d {status="Selection changed. Text was copied without cutting."},[])

consumeReceipt :: ReceiptSlot -> Text -> IO (Maybe Target) -> IO Bool
consumeReceipt ref token capture=do
  refreshTarget ref capture
  pending<-readIORef ref
  case pending of
    Just (expected,_) | token==expected->writeIORef ref Nothing >> pure True
    _->pure False

-- Restrict the receipt to owners for which frameMetadata's Copy selection
-- and the ordinary Cut command use exactly the same representation.
captureCutTarget :: Desktop -> IO (Maybe Target)
captureCutTarget d=fmap (fmap attach) selectionTarget
  where
    attach target=AttachedCutTarget (sessionAttachment d) (codeMode target) target
    codeMode (BufferTarget EditorOwner{} _ _)=composerCodeInput d
    codeMode _=False
    selectionTarget
      | Just dg<-dialog d,dialogCommandAllowed Cut d,
        field@(TextArea _ True _ range _ _):_<-drop (focus dg) (fields dg),nonempty range,
        not (streamerMode d && privateDialogField d dg field)=captureTarget d
      | dialog d==Nothing,menuCommandAvailable d Cut,not masked=do
          target<-captureTarget d
          pure $ case target of
            Just (BufferTarget (SourceOwner _ _ _ review _ _) range _)
              | not (activeConversation d),nonempty (maybe range reviewRange review)->target
            Just (BufferTarget EditorOwner{} range _)
              | composerActive d,nonempty range,synchronousCopy->target
            Just (BufferTarget QuestionOwner{} range _)
              | nonempty range->target
            _->Nothing
      | otherwise=pure Nothing
    -- Inspect only the Copy effect list. A deferred transcript copy cannot
    -- represent the draft being cut, and the speculative clipboard stays lazy.
    synchronousCopy=null (snd (runCommand Copy d {browserFrontend=False}))
    masked=streamerMode d && (maybe False (privateDocument d) (activeDocument d) ||
      maybe False (privatePreparedWindow d) (activePluginWindow d))
    nonempty range=anchor range/=caret range

captureTarget :: Desktop -> IO (Maybe Target)
captureTarget d
  | Just dg<-dialog d = case drop (focus dg) (fields dg) of
      SelectedInput{}:_->named dg
      Input{}:_->named dg
      TextArea _ True _ _ _ _:_->named dg
      _->pure Nothing
  | menu d/=Nothing || contextMenu d/=Nothing = pure Nothing
  | Just w<-activeWindow d,windowFocused d w =
      if questionActive d then case chatQuestion d of
        Just q->buffered (QuestionOwner (windowId w) (questionToken q)) (questionSelection q) (questionBuffer q)
        _->pure Nothing
      else case activeEditorMount d of
        Just mount->buffered (EditorOwner (windowId w) mount (composerFocused d)) (composerSelection d) (composerBuffer d)
        Nothing->case activeTerminal d of
          Just terminal->pure (Just (TerminalTarget (windowId w) terminal))
          _->case (bufferId w,activeDocument d) of
            (Just bid,Just doc) | documentLabel doc==Nothing,commandEnabled d Paste ->
              buffered (SourceOwner (windowId w) bid (bufferView w) (reviewSelection w) (windowHexLow w) (windowHexAscii w)) (selection w) (documentBuffer doc)
            _->pure Nothing
  | otherwise=pure Nothing
  where
    named dg=Just . DialogTarget <$> (evaluate dg >>= makeStableName)
    buffered :: Owner -> Selection -> Buffer -> IO (Maybe Target)
    buffered owner sel b=Just . BufferTarget owner sel <$> captureVersion b
