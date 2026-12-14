-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE CPP, OverloadedStrings #-}
module Hide.AgentLaunches
  ( AgentLaunches(..), LaunchUpdateFailure(..), selectedLaunch
  , readAgentLaunches, updateAgentLaunches, validateLaunch
  , readAgentResumeRecord, persistAgentResumeRecord
  ) where

import Control.Exception (IOException,try)
import Control.Concurrent.MVar (MVar,newMVar,withMVar)
import Control.Monad (unless,when)
import Data.Aeson
import Data.Aeson.Types (Parser,parseEither)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hide.Plugin.ConversationSession (LaunchSaveMode(..),ProviderSelection(..),agentLaunchName)
import Hide.Plugin.Provider
import Hide.RemoteEndpoint (withSessionLock)
import Hide.SessionServices (persistPrivateSettings)
import System.Directory (createDirectoryIfMissing,pathIsSymbolicLink)
import System.FilePath ((</>))
import System.IO (Handle,hFileSize)
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

#ifdef mingw32_HOST_OS
import Data.Bits ((.&.), (.|.))
import Hide.FileIO (withFileRead)
import qualified System.Win32.File as Windows
#else
import Control.Exception (bracket,bracketOnError)
import System.IO (hClose,hSetBinaryMode)
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix
#endif

data AgentLaunches = AgentLaunches
  { selectedLaunchName :: !Text, namedLaunches :: !(M.Map Text ProviderLaunch), virtualDefault :: !Bool }

defaultAgentLaunches :: AgentLaunches
defaultAgentLaunches=(singleLaunch (ProviderLaunch "codex-acp" [] [])) {virtualDefault=True}

singleLaunch :: ProviderLaunch -> AgentLaunches
singleLaunch launch=AgentLaunches "Default" (M.singleton "Default" launch) False

selectedLaunch :: AgentLaunches -> ProviderLaunch
selectedLaunch catalogue=namedLaunches catalogue M.! selectedLaunchName catalogue

launchValue :: ProviderLaunch -> Value
launchValue launch=object ["executable" .= executable launch,"arguments" .= arguments launch,"environment" .= M.fromList (environment launch)]

parseLaunch :: Value -> Parser ProviderLaunch
parseLaunch=withObject "launch" $ \fields->do
  launch<-ProviderLaunch <$> fields .: "executable" <*> fields .:? "arguments" .!= []
    <*> (M.toList <$> (fields .:? "environment" .!= M.empty))
  either (fail . T.unpack) pure (validateLaunch launch)

validateLaunch :: ProviderLaunch -> Either Text ProviderLaunch
validateLaunch launch
  | null (executable launch)=Left "Enter an executable."
  | any (elem '\0') (executable launch:arguments launch++concatMap (\(key,value)->[key,value]) (environment launch))=Left "NUL bytes are not valid in process arguments."
  | any (\(key,_)->null key || '=' `elem` key) (environment launch)=Left "Invalid environment variable name."
  | otherwise=Right launch

parseCatalogue :: Value -> Parser AgentLaunches
parseCatalogue value=withObject "agent launches" (\fields->
  if not (KM.member "launches" fields) then singleLaunch <$> parseLaunch value
    else do
      selected<-fields .: "selected"
      settings<-fields .: "launches" >>= traverse parseLaunch
      let names=M.keys settings
      unless (M.member selected settings && M.size settings<=64 &&
        all (\name->agentLaunchName name==Right name) names &&
        S.size (S.fromList (map T.toCaseFold names))==length names) (fail "Invalid agent launch names or selection.")
      pure (AgentLaunches selected settings False)) value

readAgentLaunches :: FilePath -> IO (Either Text AgentLaunches)
readAgentLaunches directory=do
  loaded<-readPrivateFile catalogueByteLimit (directory </> "agents.json")
  pure $ case loaded of
    Left MissingPrivateFile->Right defaultAgentLaunches
    Left UnreadablePrivateFile->Left ("Could not read agents.json."<>repair)
    Left NonregularPrivateFile->Left ("agents.json must be a regular file."<>repair)
    Left PrivateFileTooLarge->Left catalogueTooLarge
    Left PrivateReadTimedOut->Left ("Reading agents.json timed out."<>repair)
    Right bytes->case eitherDecodeStrict' bytes >>= parseEither parseCatalogue of
      Left _->Left ("Invalid agents.json."<>repair)
      Right catalogue->Right catalogue
  where repair=" Repair or move it, then reload in Options > Agents."

-- The record holds one full launch plus its working directory and provider ID.
-- Invalid records cannot seed Resume, but do not affect the launch catalogue.
readAgentResumeRecord :: FilePath -> IO (Maybe (ProviderLaunch,FilePath,Text))
readAgentResumeRecord path=do
  loaded<-readPrivateFile resumeByteLimit path
  pure $ case loaded of
    Left _->Nothing
    Right bytes->case eitherDecodeStrict' bytes >>= parseEither parseRecord of
      Left _->Nothing
      Right record->Just record
  where
    parseRecord=withObject "agent resume record" $ \fields->do
      launch<-fields .: "provider" >>= parseLaunch
      directory<-fields .: "cwd"
      ident<-fields .: "sessionId"
      unless (resumeIdValid ident) (fail "Invalid provider session ID.")
      pure (launch,directory,ident)

persistAgentResumeRecord :: FilePath -> ProviderLaunch -> FilePath -> Text -> IO (Either Text ())
persistAgentResumeRecord path launch directory ident
  | not (resumeIdValid ident)=pure (Left "Invalid provider session ID.")
  | not (launchFitsCatalogue launch) || not (encodedWithin resumeByteLimit value)=
      pure (Left "Saved provider session exceeds the 1.25 MiB limit.")
  | otherwise=persistPrivateSettings path value
  where value=object ["provider" .= launchValue launch,"cwd" .= directory,"sessionId" .= ident]

resumeByteLimit :: Int
resumeByteLimit=catalogueByteLimit+256*1024

resumeIdValid :: Text -> Bool
resumeIdValid ident=not (T.null ident) && T.length (T.take 4097 ident)<=4096 && not (T.any (<' ') ident)

data PrivateFileFailure
  = MissingPrivateFile | UnreadablePrivateFile | NonregularPrivateFile | PrivateFileTooLarge | PrivateReadTimedOut

readPrivateFile :: Int -> FilePath -> IO (Either PrivateFileFailure BS.ByteString)
readPrivateFile limit path=do
  result<-try (timeout 5000000 (readRegularFile limit path))
  case result of
    Left err | isDoesNotExistError err->do
      -- An existing link with no target is configured but unavailable.
      link<-try (pathIsSymbolicLink path)
      pure $ Left $ case link of
        Right False->MissingPrivateFile
        Left failure | isDoesNotExistError failure->MissingPrivateFile
        _->UnreadablePrivateFile
    Left _->pure (Left UnreadablePrivateFile)
    Right Nothing->pure (Left PrivateReadTimedOut)
    Right (Just loaded)->pure loaded

catalogueByteLimit :: Int
catalogueByteLimit=1024*1024

catalogueTooLarge :: Text
catalogueTooLarge="agents.json exceeds the 1 MiB limit. Reduce the saved launch settings, then try again."

readRegularFile :: Int -> FilePath -> IO (Either PrivateFileFailure BS.ByteString)
#ifdef mingw32_HOST_OS
readRegularFile limit path=do
  attributes<-Windows.getFileAttributes path
  if attributes .&. (Windows.fILE_ATTRIBUTE_DIRECTORY .|. Windows.fILE_ATTRIBUTE_REPARSE_POINT)/=0
    then pure (Left NonregularPrivateFile)
    else withFileRead path (readPrivateHandle limit)
#else
readRegularFile limit path=do
  status<-Posix.getFileStatus path
  if not (Posix.isRegularFile status) then pure (Left NonregularPrivateFile)
  else if toInteger (Posix.fileSize status)>toInteger limit then pure (Left PrivateFileTooLarge)
  else bracket openRegular hClose (\handle->hSetBinaryMode handle True >> readPrivateHandle limit handle)
  where
    -- O_NONBLOCK makes open safe even if a FIFO replaces the path after stat.
    openRegular=bracketOnError open Posix.closeFd $ \descriptor->do
      regular<-Posix.isRegularFile <$> Posix.getFdStatus descriptor
      unless regular (ioError (userError "Private settings are not a regular file."))
      Posix.fdToHandle descriptor
#if MIN_VERSION_unix(2,8,0)
    open=Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags {Posix.nonBlock=True,Posix.cloexec=True}
#else
    open=Posix.openFd path Posix.ReadOnly Nothing Posix.defaultFileFlags {Posix.nonBlock=True}
#endif
#endif

readPrivateHandle :: Int -> Handle -> IO (Either PrivateFileFailure BS.ByteString)
readPrivateHandle limit handle=do
  size<-hFileSize handle
  if size>toInteger limit then pure (Left PrivateFileTooLarge) else do
    -- A concurrent in-place writer can grow the file after the size check.
    bytes<-BS.hGet handle (limit+1)
    pure (if BS.length bytes>limit then Left PrivateFileTooLarge else Right bytes)

encodedWithin :: Int -> Value -> Bool
encodedWithin limit value=BL.length (BL.take (fromIntegral limit+1) (encode value))<=fromIntegral limit

-- Bound conversion of a new launch's String fields to Aeson Text before
-- checking the byte size of the whole catalogue. Count even empty arguments.
launchFitsCatalogue :: ProviderLaunch -> Bool
launchFitsCatalogue launch=within catalogueByteLimit
  (executable launch:arguments launch++concatMap (\(name,value)->[name,value]) (environment launch))
  where
    within _ []=True
    within remaining (part:rest)=
      let count=length (take remaining part)
      in count<remaining && within (remaining-count-1) rest

data LaunchUpdateFailure
  = LaunchCatalogueUnreadable !Text
  | LaunchUpdateRejected !Text !AgentLaunches
  | LaunchUpdateUnavailable !Text

-- | Re-read the private catalogue under the host lock, then compare only the
-- profile the user selected or edited. Preserve unrelated daemon updates.
updateAgentLaunches :: FilePath -> Maybe Text -> Maybe Text -> M.Map Text ProviderLaunch -> ProviderSelection
  -> IO (Either LaunchUpdateFailure AgentLaunches)
updateAgentLaunches directory _ _ _ ReloadProviderLaunches=
  either (Left . LaunchCatalogueUnreadable) Right <$> readAgentLaunches directory
updateAgentLaunches directory active editing expected selection=do
  outcome<-try $ withMVar catalogueWriteLock $ \_->do
    createDirectoryIfMissing True directory
    withSessionLock (directory </> "agents.json.lock") $ do
      loaded<-readAgentLaunches directory
      case loaded of
        Left err->pure (Left (LaunchCatalogueUnreadable err))
        Right current->case applySelection current of
          Left err->pure (Left (LaunchUpdateRejected err current))
          Right updated->do
            let value=object ["selected" .= selectedLaunchName updated,
                              "launches" .= M.map launchValue (namedLaunches updated)]
            -- Check only a bounded prefix and use the private settings writer.
            if not (encodedWithin catalogueByteLimit value)
              then pure (Left (LaunchUpdateRejected catalogueTooLarge current))
              else do
                saved<-persistPrivateSettings (directory </> "agents.json") value
                pure (either (const (Left (LaunchUpdateRejected "Could not save agent launch settings." current)))
                  (const (Right updated {virtualDefault=False})) saved)
  pure $ case outcome of
    Left (_::IOException)->Left (LaunchUpdateUnavailable "Agent launch settings are busy or unavailable. Try again.")
    Right result->result
  where
    applySelection current=case selection of
      SelectProvider name->do
        unchanged current name
        pure current {selectedLaunchName=name}
      RemoveProvider name->do
        unchanged current name
        when (Just name==active) (Left "The current launch cannot be removed.")
        when (name==selectedLaunchName current) (Left "The saved default cannot be removed. Select a different launch first.")
        pure current {namedLaunches=M.delete name (namedLaunches current)}
      SaveProvider mode input launch->do
        name<-agentLaunchName input
        unless (launchFitsCatalogue launch) (Left catalogueTooLarge)
        checked<-validateLaunch launch
        let names=namedLaunches current
        if mode==EditLaunch && Just name==editing then unchanged current name else do
          when (any ((==T.toCaseFold name) . T.toCaseFold) (M.keys names))
            (Left "That launch name is already saved. Select it before editing, or choose a new name.")
          when (M.size names>=64) (Left "The agent launch catalogue already has 64 entries.")
        pure (AgentLaunches name (M.insert name checked names) False)
    unchanged current name=case M.lookup name expected of
      Just old | M.lookup name (namedLaunches current)==Just old->Right ()
      _->Left "This launch changed in another editor. Review the current settings before trying again."

-- POSIX file locks are process-scoped. Serialize catalogue workers in this
-- process too, including callers supplying more than one conversation runtime.
{-# NOINLINE catalogueWriteLock #-}
catalogueWriteLock :: MVar ()
catalogueWriteLock=unsafePerformIO (newMVar ())
