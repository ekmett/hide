-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Hide.ACP
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings
--
-- Bounded newline-delimited JSON-RPC transport for an ACP subprocess.
--
-- Reader/writer workers publish protocol events and failures through a queue;
-- stderr retains a bounded diagnostic tail. A separate supervisor owns process-tree
-- shutdown. Requests correlate by ID, while
-- prepared responses separate expensive encoding from later authorization and
-- sending. Session policy belongs to callers, not the transport.
module Hide.ACP
  ( ProviderLaunch(..), Client, Event(..), startClient, startClientWithEnvironment, stopClient, request, PreparedRequest, prepareRequest, requestPrepared, notify, respond, PreparedResponse, prepareResponse, respondPrepared, respondPreparedWhen, pollEvents ) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, unless, void, when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.Environment (getEnvironment)
import System.Info (os)
import System.IO
import System.Process hiding (cleanupProcess)
import System.Timeout (timeout)
import Hide.Plugin.Provider (ProviderLaunch(..))

data Event = Response Int (Either Value Value) | Notification Text Value | Request Value Text Value | Disconnected Text
  deriving (Eq, Show)
data State = State
  { outgoing :: !(Seq.Seq (Int,BL.ByteString)), outgoingBytes :: !Int
  , incoming :: !(Seq.Seq (Int,Event)), incomingBytes :: !Int
  , pending :: !IS.IntSet, nextId :: !Int, failure :: !(Maybe Text) }
-- | Opaque owner of the provider process and transport workers; stop it after use.
data Client = Client { state :: TVar State, wakeWriter :: MVar (), disconnect :: Text -> IO (), closeClient :: IO () }

-- Both queues and individual frames are bounded; a stalled peer cannot grow them indefinitely.
frameLimit, queueLimit :: Int
frameLimit = 16 * 1024 * 1024
queueLimit = 32 * 1024 * 1024

-- | Start with current process inheritance and the launch's explicit overrides.
startClient :: ProviderLaunch -> FilePath -> IO Client
startClient launch root = mask_ $ do
  inherited <- getEnvironment
  startClientWithEnvironment launch
    {environment=Map.toList (Map.union (Map.fromList (environment launch)) (Map.fromList inherited))} root

-- | Start with the launch's complete captured environment. No variables are
-- inherited here: the same snapshot can own both process input and redaction.
startClientWithEnvironment :: ProviderLaunch -> FilePath -> IO Client
startClientWithEnvironment launch root = mask_ $ do
  (Just input, Just output, Just errors, process) <- createProcess
    (proc (executable launch) (arguments launch))
      { cwd = Just root, env = Just (environment launch)
      , std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True }
  pid <- getPid process
  let terminateProvider = do
        -- Terminate the private process group, including adapter-owned children.
        -- Windows terminateProcess uses the process handle; taskkill covers its children.
        case pid of
          Just ident | os == "mingw32" -> ignore (readProcessWithExitCode "taskkill" ["/PID", show ident, "/T", "/F"] "")
                     | otherwise -> ignore (readProcessWithExitCode "/bin/kill" ["-KILL", "--", "-" ++ show ident] "")
          Nothing -> pure ()
        ignore (terminateProcess process)
      closeProcess = do
        mapM_ (ignore . hClose) [input,output,errors]
        void (timeout 1000000 (waitForProcess process))
      cleanupProcess = terminateProvider >> closeProcess
  (do
    mapM_ (`hSetBinaryMode` True) [input,output,errors]
    shared <- newTVarIO (State Seq.empty 0 Seq.empty 0 IS.empty 1 Nothing)
    wake <- newEmptyMVar
    stopped <- newEmptyMVar
    finished <- newEmptyMVar
    workers <- newEmptyMVar
    errorTail <- newMVar BS.empty
    let failClient reason = do
          tailBytes <- readMVar errorTail
          let message = reason <> if BS.null tailBytes then "" else "\n" <> TE.decodeUtf8With lenientDecode tailBytes
          first <- atomically $ modifyState shared $ \s -> case failure s of
            Just _ -> pure (s,False)
            Nothing -> pure (s { failure = Just message, outgoing = Seq.empty, outgoingBytes = 0, pending = IS.empty
              , incoming = incoming s Seq.>< Seq.fromList [(0,event) | event<-Disconnected message : [Response ident (Left (rpcError message)) | ident <- IS.toList (pending s)]] },True)
          when first (void (tryPutMVar stopped ()))
        failed (e :: IOException) = failClient ("ACP: " <> T.pack (displayException e))
        receive size event = do
          accepted <- atomically $ modifyState shared $ \s ->
            if failure s /= Nothing then pure (s,True)
            else if incomingBytes s + size > queueLimit || Seq.length (incoming s) >= 4096 then pure (s,False)
            else pure (s { incoming = incoming s Seq.|> (size,event), incomingBytes = incomingBytes s + size
                        , pending = case event of Response ident _ -> IS.delete ident (pending s); _ -> pending s },True)
          unless accepted (failClient "ACP: incoming event queue exceeded limit")
        writer = forever $ do
          takeMVar wake
          let drain = do
                item <- atomically $ modifyState shared $ \s -> case Seq.viewl (outgoing s) of
                  Seq.EmptyL -> pure (s,Nothing)
                  (size,body) Seq.:< rest -> pure (s {outgoing = rest, outgoingBytes = outgoingBytes s - size},Just body)
                case item of
                  Nothing -> pure ()
                  Just body -> BL.hPutStr input body >> BS.hPut input "\n" >> hFlush input >> drain
          drain
        -- Retain the bounded bytes now, not a chain of truncations that only
        -- runs when the provider fails and somebody reads its diagnostic tail.
        drainer = do
          chunk <- BS.hGetSome errors 4096
          unless (BS.null chunk) $ do
            modifyMVar_ errorTail (\old -> let bytes = old <> chunk in evaluate (BS.copy (BS.drop (max 0 (BS.length bytes - 4096)) bytes)))
            drainer
    -- A separate supervisor owns cleanup, so no worker kills itself or waits on its own handle lock.
    void $ forkIO $ (do
      readMVar stopped
      tids <- readMVar workers
      -- Windows synchronous pipe reads can defer thread cancellation until EOF.
      -- Kill the provider tree first, including descendants holding those pipes.
      terminateProvider
      mapM_ killThread tids
      closeProcess) `finally` putMVar finished ()
    tids <- sequence
      [ forkIOWithUnmask (\unmask -> unmask (readFrames output receive) `catch` failed)
      , forkIOWithUnmask (\unmask -> unmask writer `catch` failed)
      , forkIOWithUnmask (\unmask -> unmask drainer `catch` (\(_ :: IOException) -> pure ())) ]
    putMVar workers tids
    pure (Client shared wake failClient (failClient "ACP: client stopped" >> readMVar finished))
    ) `onException` cleanupProcess

ignore :: IO a -> IO ()
ignore action = void action `catch` (\(_ :: IOException) -> pure ())

stopClient :: Client -> IO ()
stopClient = closeClient

rpcError :: Text -> Value
rpcError message = object ["code" .= (-32603 :: Int), "message" .= message]

-- | Queue a request and return its correlation ID. Local queue failures arrive
-- as error Response events rather than a successful provider reply.
request :: Client -> Text -> Value -> IO Int
request client method params=do
  prepared<-prepareRequest client method params
  let PreparedRequest _ ident _=prepared
  result<-requestPrepared prepared (pure True)
  case result of
    Left reason->atomically $ modifyState (state client) $ \s->pure (s {incoming=incoming s Seq.|> (0,Response ident (Left (rpcError reason)))},())
    _->pure ()
  pure ident

-- | Encoding and byte counting happen before the final atomic send admission.
-- Allocating a correlation ID grants no send authority.
data PreparedRequest = PreparedRequest !Client !Int !PreparedResponse

-- | Prepare one bounded request on its owning worker without enqueueing it.
prepareRequest :: Client -> Text -> Value -> IO PreparedRequest
prepareRequest client method params=do
  ident<-atomically $ modifyState (state client) $ \s->pure (s {nextId=nextId s+1},nextId s)
  frame<-prepareMessage (object ["jsonrpc" .= ("2.0"::Text),"id" .= ident,"method" .= method,"params" .= params])
  pure (PreparedRequest client ident frame)

-- | Atomically check the original submission and enqueue its prepared bytes.
-- After retirement a request cannot commit. Success acknowledges local transport
-- admission; provider response/completion is a later, separately owned event.
requestPrepared :: PreparedRequest -> STM Bool -> IO (Either Text (Maybe Int))
requestPrepared (PreparedRequest client ident (PreparedResponse size body)) current=do
  admitted<-atomically $ modifyState (state client) $ \s->do
    let problem=case failure s of
          Just _->Just "ACP provider disconnected before the request could be sent."
          Nothing | size>frameLimit || outgoingBytes s+size>queueLimit || IS.size (pending s)>=1024->Just "ACP: outgoing request queue exceeded limit"
                  | otherwise->Nothing
    case problem of
      Just reason->pure (s,Left reason)
      Nothing->do
        live<-current
        if not live then pure (s,Right Nothing) else pure (s {outgoing=outgoing s Seq.|> (size,body),
          outgoingBytes=outgoingBytes s+size,pending=IS.insert ident (pending s)},Right (Just ident))
  case admitted of Right (Just _)->void (tryPutMVar (wakeWriter client) ()); _->pure ()
  pure admitted

-- Transport state transactions contain only small identities and bounded queue
-- operations. Expensive framing and plugin work never execute in this owner.
-- Force the strict state here: idle polls also update byte counters, and must
-- not accumulate subtraction thunks or retain previously consumed events.
modifyState :: TVar State -> (State -> STM (State,a)) -> STM a
modifyState shared update=do
  previous<-readTVar shared
  (next,result)<-update previous
  writeTVar shared $! next
  pure result

notify :: Client -> Text -> Value -> IO ()
notify client method params = enqueue client (object ["jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= params])

-- Prepared frames contain no deferred JSON encoding or byte counting. File
-- capture workers may prepare one, but only the session may authorize sending.
data PreparedResponse = PreparedResponse !Int BL.ByteString

-- | Encode and size-check a response without sending or authorizing it.
prepareResponse :: Value -> Either Value Value -> IO PreparedResponse
prepareResponse ident result = prepareMessage (object (["jsonrpc" .= ("2.0" :: Text), "id" .= ident] ++ either (\e -> ["error" .= e]) (\r -> ["result" .= r]) result))

respond :: Client -> Value -> Either Value Value -> IO ()
respond client ident result = prepareResponse ident result >>= respondPrepared client

prepareMessage :: Value -> IO PreparedResponse
prepareMessage value = do
  let body=encode value
  -- Escaping can expand a legal input beyond the frame limit. Stop encoding
  -- after that boundary and retain no rejected payload.
  size<-evaluate (fromIntegral (BL.length (BL.take (fromIntegral frameLimit+1) body)))
  pure (PreparedResponse size (if size>frameLimit then BL.empty else body))

enqueue :: Client -> Value -> IO ()
enqueue client value = prepareMessage value >>= respondPrepared client

-- | Enqueue a prepared response; queue overflow disconnects the transport.
respondPrepared :: Client -> PreparedResponse -> IO ()
respondPrepared client frame=void (respondPreparedWhen client frame (pure True))

-- | Admit a prepared native response against its original host lifetime in the
-- same transaction as transport enqueue. True means that exact frame committed;
-- retirement or transport failure returns False without sending it.
respondPreparedWhen :: Client -> PreparedResponse -> STM Bool -> IO Bool
respondPreparedWhen client (PreparedResponse size body) current = do
  accepted <- atomically $ modifyState (state client) $ \s ->do
    live<-current
    if not live || failure s /= Nothing then pure (s,Nothing)
    else if size > frameLimit || outgoingBytes s + size > queueLimit || Seq.length (outgoing s) >= 4096 then pure (s,Just False)
    else pure (s { outgoing = outgoing s Seq.|> (size,body), outgoingBytes = outgoingBytes s + size },Just True)
  case accepted of
    Just True->void (tryPutMVar (wakeWriter client) ()) >> pure True
    Just False->disconnect client "ACP: outgoing message queue exceeded limit" >> pure False
    Nothing->pure False

-- | Drain a bounded event batch so a caller can return to other session work.
pollEvents :: Client -> IO [Event]
pollEvents client = atomically $ modifyState (state client) $ \s -> do
  -- The session consumes events while holding the desktop lock. Bound both
  -- count and bytes so a tool burst yields to keyboard/mouse between batches.
  -- A single legal frame may exceed this budget; it must still make progress.
  let takeBatch count bytes pending = case Seq.viewl pending of
        (size,event) Seq.:< rest | count<32 && (count==0 || bytes+size<=262144) ->
          let (batch,used,remaining)=takeBatch (count+1) (bytes+size) rest
          in (event:batch,used,remaining)
        _ -> ([],bytes,pending)
      (events,consumed,left)=takeBatch (0::Int) 0 (incoming s)
  pure (s {incoming=left,incomingBytes=incomingBytes s-consumed},events)

-- Chunked reading bounds memory even when a peer never writes a newline, and
-- delays UTF-8 decoding until a complete frame is available.
readFrames :: Handle -> (Int -> Event -> IO ()) -> IO ()
readFrames stream receive = loop [] 0 BS.empty
  where
    loop pieces size buffer = case BS.elemIndex 10 buffer of
      Just end -> do
        let (part,rest) = BS.splitAt end buffer
        checkSize (size + BS.length part)
        let body = BS.concat (reverse (part:pieces))
        value <- either (ioError . userError . ("Invalid ACP JSON: " ++)) pure (eitherDecodeStrict' body)
        event <- either (ioError . userError) pure (parseEvent value)
        receive (BS.length body) event
        loop [] 0 (BS.drop 1 rest)
      Nothing -> do
        let total = size + BS.length buffer
        checkSize total
        chunk <- BS.hGetSome stream 4096
        when (BS.null chunk) (ioError (userError (if total == 0 then "Provider closed stdout" else "Truncated ACP frame")))
        loop (if BS.null buffer then pieces else buffer:pieces) total chunk
    checkSize size = when (size > frameLimit) (ioError (userError "Oversized ACP frame"))

parseEvent :: Value -> Either String Event
parseEvent (Object o)
  | KM.lookup "jsonrpc" o == Just (String "2.0") = case KM.lookup "method" o of
      Just (String method) -> let params = fromMaybe Null (KM.lookup "params" o) in case KM.lookup "id" o of
        Nothing -> Right (Notification method params)
        Just ident@(String _) -> Right (Request ident method params)
        Just ident@(Number _) -> Right (Request ident method params)
        _ -> Left "Invalid ACP request id"
      Nothing -> case (KM.lookup "id" o >>= parseMaybe parseJSON, KM.lookup "result" o, KM.lookup "error" o) of
        (Just ident,Just result,Nothing) -> Right (Response ident (Right result))
        (Just ident,Nothing,Just err@(Object _)) -> Right (Response ident (Left err))
        _ -> Left "Invalid ACP response"
      _ -> Left "Invalid ACP method"
parseEvent _ = Left "Invalid ACP JSON-RPC message"
