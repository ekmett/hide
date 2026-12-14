-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
module Hide.AgentLaunches
  ( AgentLaunches(..), LaunchUpdateFailure(..), selectedLaunch
  , readAgentLaunches, updateAgentLaunches, validateLaunch, launchValue, parseLaunch
  ) where

import Control.Exception (IOException,try)
import Control.Concurrent.MVar (MVar,newMVar,withMVar)
import Control.Monad (unless,when)
import Data.Aeson
import Data.Aeson.Types (Parser,parseEither)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hide.Plugin.ConversationSession (ProviderSelection(..),agentLaunchName)
import Hide.Plugin.Provider
import Hide.RemoteEndpoint (withSessionLock)
import Hide.SessionServices (persistPrivateSettings)
import System.Directory (createDirectoryIfMissing,pathIsSymbolicLink)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)

data AgentLaunches = AgentLaunches
  { selectedLaunchName :: !Text, namedLaunches :: !(M.Map Text ProviderLaunch) }

defaultAgentLaunches :: AgentLaunches
defaultAgentLaunches=singleLaunch (ProviderLaunch "codex-acp" [] [])

singleLaunch :: ProviderLaunch -> AgentLaunches
singleLaunch=AgentLaunches "Default" . M.singleton "Default"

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
      pure (AgentLaunches selected settings)) value

readAgentLaunches :: FilePath -> IO (Either Text AgentLaunches)
readAgentLaunches directory=do
  let file=directory </> "agents.json"
      unreadable=Left "Could not read agents.json. Repair or move it, then reload in Options > Agents."
  loaded<-try (BS.readFile file)
  case loaded of
    Left err | isDoesNotExistError err->do
      -- An existing link with no target is configured but unavailable.
      link<-try (pathIsSymbolicLink file)
      pure $ case link of
        Right True->unreadable
        Right False->Right defaultAgentLaunches
        Left failure | isDoesNotExistError failure->Right defaultAgentLaunches
                     | otherwise->unreadable
    Left _->pure unreadable
    Right bytes->pure $ case eitherDecodeStrict' bytes >>= parseEither parseCatalogue of
      Left _->Left "Invalid agents.json. Repair or move it, then reload in Options > Agents."
      Right catalogue->Right catalogue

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
            saved<-persistPrivateSettings (directory </> "agents.json") (object ["selected" .= selectedLaunchName updated,
              "launches" .= M.map launchValue (namedLaunches updated)])
            pure (either (const (Left (LaunchUpdateRejected "Could not save agent launch settings." current))) (const (Right updated)) saved)
  pure $ case outcome of
    Left (_::IOException)->Left (LaunchUpdateUnavailable "Agent launch settings are busy or unavailable. Try again.")
    Right result->result
  where
    applySelection current=case selection of
      ReloadProviderLaunches->Left "Reload does not modify saved launch settings."
      SelectProvider name->do
        unchanged current name
        pure current {selectedLaunchName=name}
      RemoveProvider name->do
        unchanged current name
        when (Just name==active) (Left "The current launch cannot be removed.")
        when (name==selectedLaunchName current) (Left "The saved default cannot be removed. Select a different launch first.")
        pure current {namedLaunches=M.delete name (namedLaunches current)}
      SaveProvider input launch->do
        name<-agentLaunchName input
        checked<-validateLaunch launch
        let names=namedLaunches current
        if Just name==editing then unchanged current name else do
          when (any ((==T.toCaseFold name) . T.toCaseFold) (M.keys names))
            (Left "That launch name is already saved. Select it before editing, or choose a new name.")
          when (M.size names>=64) (Left "The agent launch catalogue already has 64 entries.")
        pure (AgentLaunches name (M.insert name checked names))
    unchanged current name=case M.lookup name expected of
      Just old | M.lookup name (namedLaunches current)==Just old->Right ()
      _->Left "This launch changed in another editor. Review the current settings before trying again."

-- POSIX file locks are process-scoped. Serialize catalogue workers in this
-- process too, including callers supplying more than one conversation runtime.
{-# NOINLINE catalogueWriteLock #-}
catalogueWriteLock :: MVar ()
catalogueWriteLock=unsafePerformIO (newMVar ())
