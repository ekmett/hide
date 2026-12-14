-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- | Private Resume sidecar scheduling and startup replay capture. The
-- conversation owner decides which acquisition and record to adopt.
module Hide.ConversationResume
  ( ResumeRecord, ResumeWriter, withResumeWriter, saveResumeRecord, takeResumeSaveError
  , newReplayCapture
  ) where

import Control.Concurrent.Async (asyncWithUnmask,wait)
import qualified Control.Concurrent.STM as STM
import Control.Exception (IOException,bracket,evaluate,try)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.IORef (IORef,atomicModifyIORef',newIORef,readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hide.Plugin.Agent (ProviderReplay(..),ReplayedMessage(..),providerReplayMessageLimit,providerReplayByteLimit,providerReplayEntryByteLimit)
import Hide.Plugin.Provider (ProviderLaunch)

type ResumeRecord = (ProviderLaunch,FilePath,Text)

data ResumeSaves = ResumeSaves
  { resumeSavesClosed :: !Bool
  , resumeSaveSerial :: !Integer
  , resumeSavePending :: !(Maybe ResumeRecord)
  , resumeSaveError :: !(Maybe Text)
  }

type ResumeWriter = STM.TVar ResumeSaves

-- One write may be active and the newest adopted record may be waiting.
-- Admitting a newer record also expires any feedback from older writes.
withResumeWriter :: (ResumeRecord -> IO (Either Text ())) -> (ResumeWriter -> IO a) -> IO a
withResumeWriter save action=do
  writer<-STM.newTVarIO (ResumeSaves False 0 Nothing Nothing)
  let work=do
        next<-STM.atomically $ do
          state<-STM.readTVar writer
          case resumeSavePending state of
            Just record->do
              STM.writeTVar writer state {resumeSavePending=Nothing}
              pure (Just (resumeSaveSerial state,record))
            Nothing | resumeSavesClosed state->pure Nothing
            Nothing->STM.retry
        forM_ next $ \(serial,record)->do
          attempted<-try (save record) :: IO (Either IOException (Either Text ()))
          case either (const (Left "Private settings are unavailable.")) id attempted of
            Left err->STM.atomically $ STM.modifyTVar' writer $ \state->
              if resumeSaveSerial state==serial then state {resumeSaveError=Just err} else state
            Right ()->pure ()
          work
      finish worker=do
        STM.atomically $ STM.modifyTVar' writer (\state->state {resumeSavesClosed=True})
        wait worker
  bracket (asyncWithUnmask (\unmask->unmask work)) finish (const (action writer))

saveResumeRecord :: ResumeWriter -> ResumeRecord -> IO ()
saveResumeRecord writer record=STM.atomically $ STM.modifyTVar' writer $ \state->state
  {resumeSaveSerial=resumeSaveSerial state+1,resumeSavePending=Just record,resumeSaveError=Nothing}

takeResumeSaveError :: ResumeWriter -> IO (Maybe Text)
takeResumeSaveError writer=do
  state<-STM.readTVarIO writer
  case resumeSaveError state of
    Nothing->pure Nothing
    Just _->STM.atomically $ do
      latest<-STM.readTVar writer
      STM.writeTVar writer latest {resumeSaveError=Nothing}
      pure (resumeSaveError latest)

data StartupReplay = ReplayOpen | ReplayStaged !ProviderReplay | ReplaySealed

-- Each acquisition has a one-shot callback and a seal. Sealing prevents
-- late callbacks from changing the replay that the editor can adopt.
newReplayCapture :: [Text] -> IO (ProviderReplay -> IO (), IO (Maybe ProviderReplay))
newReplayCapture secrets=do
  ref<-newIORef ReplayOpen
  let seal=atomicModifyIORef' ref $ \state->(ReplaySealed,case state of
        ReplayStaged batch->Just batch
        _->Nothing)
  pure (stageStartupReplay ref secrets,seal)

-- The provider callback runs off the editor thread. Check the bounded shape
-- and redact the known bindings even for an independent provider adapter.
stageStartupReplay :: IORef StartupReplay -> [Text] -> ProviderReplay -> IO ()
stageStartupReplay ref secrets batch=do
  state<-readIORef ref
  case state of
    ReplayOpen->do
      prepared<-evaluate (boundReplay secrets batch)
      atomicModifyIORef' ref (\current->case current of
        ReplayOpen->(ReplayStaged prepared,())
        _->(current,()))
    _->pure ()

boundReplay :: [Text] -> ProviderReplay -> ProviderReplay
boundReplay secrets (ProviderReplay messages omitted)=
  let (prefix,extra)=splitAt providerReplayMessageLimit messages
      (_,complete,dropped)=foldl' retain (0,[],omitted || not (null extra)) prefix
  in ProviderReplay (reverse complete) dropped
  where
    keys=filter (not . T.null) secrets
    retain (used,kept,dropped) message=
      let (wrap,raw)=case message of
            ReplayedUser text->(ReplayedUser,text)
            ReplayedAssistant text->(ReplayedAssistant,text)
          bounded=T.take (providerReplayEntryByteLimit+1) raw
          visible=foldr (\key->T.replace key "[private]") bounded keys
          size=BS.length (TE.encodeUtf8 visible)
      in if T.length bounded>providerReplayEntryByteLimit || size>providerReplayEntryByteLimit ||
          used+size>providerReplayByteLimit
        then (used,kept,True)
        else if size==0 then (used,kept,dropped)
          else let entry=wrap (T.copy visible)
               in entry `seq` (used+size,entry:kept,dropped)
