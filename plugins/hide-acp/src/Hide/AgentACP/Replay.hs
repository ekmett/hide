-- SPDX-FileCopyrightText: 2026 Edward Kmett
-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}

-- | Decode display text and accumulate a bounded, redacted history. The ACP
-- runtime owns session identity, request correlation and replay publication.
module Hide.AgentACP.Replay
  ( Replay, ReplayChunk, emptyReplay, decodeReplayChunk, appendReplayChunk, finishReplay
  ) where

import Control.Monad (foldM)
import Data.Aeson (Value(..), (.:), withObject)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Ord (Down(..))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hide.Plugin.Agent
  ( ProviderReplay(..), ReplayedMessage(..), providerReplayMessageLimit
  , providerReplayByteLimit, providerReplayEntryByteLimit
  )

data Replay = Replay ![Text] !ReplayBuffer
data ReplayRole = ReplayUser | ReplayAssistant deriving Eq
data ReplayKey = ReplayKey !ReplayRole !(Maybe Text) deriving Eq
data ReplayChunk = ReplayChunk !ReplayKey !(Maybe Text) | InvalidReplayChunk
data ReplayEntry = ReplayEntry !ReplayKey !(Maybe (Int,[Text]))
data ReplayBuffer = ReplayBuffer !(Maybe ReplayEntry) !(Seq.Seq (Int,ReplayedMessage)) !Int !Bool

emptyReplay :: [Text] -> Replay
emptyReplay keys=Replay (sortOn (Down . T.length) (filter (not . T.null) keys))
  (ReplayBuffer Nothing Seq.empty 0 False)

decodeReplayChunk :: Value -> Maybe ReplayChunk
decodeReplayChunk=parseMaybe $ withObject "history update" $ \fields->do
  role<-fields .: "sessionUpdate" >>= \kind->case (kind::Text) of
    "user_message_chunk"->pure ReplayUser
    "agent_message_chunk"->pure ReplayAssistant
    _->fail "Not a history message"
  let content=KM.lookup "content" fields >>= parseMaybe (withObject "history content" $ \block->do
        kind<-block .: "type"
        if kind==("text"::Text) then block .: "text" else fail "Not a text block")
      withId ident=ReplayChunk (ReplayKey role ident) content
  -- Optional IDs group same-role chunks. Copy only bounded IDs into the buffer.
  pure $ case KM.lookup "messageId" fields of
    Nothing->withId Nothing
    Just (String ident) | not (T.null ident),T.length (T.take 257 ident)<=256->withId (Just (T.copy ident))
    _->InvalidReplayChunk

finishReplay :: Replay -> ProviderReplay
finishReplay (Replay keys buffered)=case finishReplayMessage keys buffered of
  ReplayBuffer _ messages _ omitted->ProviderReplay (map snd (toList messages)) omitted

appendReplayChunk :: ReplayChunk -> Replay -> Replay
appendReplayChunk chunk (Replay keys buffered)=Replay keys $ case chunk of
  InvalidReplayChunk->case buffered of
    ReplayBuffer _ messages bytes _->ReplayBuffer Nothing messages bytes True
  ReplayChunk key content->
    let active=case buffered of
          ReplayBuffer (Just (ReplayEntry current _)) _ _ _ | key==current->buffered
          _->finishReplayMessage keys buffered
    in append key content active
  where
    append key (Just text) (ReplayBuffer current messages bytes omitted)=
      let (used,chunks)=case current of
            Just (ReplayEntry _ (Just kept))->kept
            _->(0,[])
          size=replayTextBytes (T.take (providerReplayEntryByteLimit+1) text)
      in case current of
        Just (ReplayEntry _ Nothing)->ReplayBuffer current messages bytes omitted
        _ | used+size>providerReplayEntryByteLimit->ReplayBuffer (Just (ReplayEntry key Nothing)) messages bytes True
          | T.null text->ReplayBuffer current messages bytes omitted
          | otherwise->let copied=T.copy text
                       in copied `seq` ReplayBuffer (Just (ReplayEntry key (Just (used+size,copied:chunks)))) messages bytes omitted
    append _ Nothing (ReplayBuffer current messages bytes _)=ReplayBuffer current messages bytes True

finishReplayMessage :: [Text] -> ReplayBuffer -> ReplayBuffer
finishReplayMessage keys (ReplayBuffer entry messages bytes omitted)=case entry of
  Just (ReplayEntry (ReplayKey role _) (Just (_,chunks))) ->
    case redactReplay keys (T.concat (reverse chunks)) of
      Just text->
        let message=case role of ReplayUser->ReplayedUser text; ReplayAssistant->ReplayedAssistant text
            size=replayTextBytes text
        in keepRecent (messages Seq.|> (size,message)) (bytes+size) omitted
      Nothing->ReplayBuffer Nothing messages bytes True
  _->ReplayBuffer Nothing messages bytes omitted
  where
    keepRecent entries retained lost
      | Seq.length entries<=providerReplayMessageLimit && retained<=providerReplayByteLimit=
          ReplayBuffer Nothing entries retained lost
      | (size,_) Seq.:< rest<-Seq.viewl entries=keepRecent rest (retained-size) True
      | otherwise=ReplayBuffer Nothing Seq.empty 0 True

replayTextBytes :: Text -> Int
replayTextBytes=BS.length . TE.encodeUtf8

redactReplay :: [Text] -> Text -> Maybe Text
redactReplay keys input=do
  -- Assemble first so even a credential split across chunks is scrubbed. Stop
  -- before retaining any message whose redaction exceeds the entry budget.
  scrubbed<-foldM (\text key->bounded (T.replace key "[private]" text)) input keys
  bounded (T.concat (redactHex scrubbed))
  where
    bounded text
      | replayTextBytes text<=providerReplayEntryByteLimit=Just text
      | otherwise=Nothing
    -- Historical grants are 48 hex digits. Replace the entire maximal run when
    -- it can contain one, including a grant adjacent to another hex character.
    redactHex text
      | T.null text=[]
      | otherwise=
          let (before,rest)=T.break hex text
              (digits,after)=T.span hex rest
          in before:(if T.length digits>=48 then "[private]" else digits):redactHex after
    hex c=c>='0' && c<='9' || c>='a' && c<='f' || c>='A' && c<='F'

