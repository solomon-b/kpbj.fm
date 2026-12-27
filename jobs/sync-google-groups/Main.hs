module Main (main) where

--------------------------------------------------------------------------------

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Set (Set)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Text.IO qualified as Text
import Database qualified
import Domain.Types.EmailAddress (EmailAddress)
import Effects.Database.Execute (execQuery)
import GoogleGroups
import Hasql.Statement qualified as Hasql
import Job (JobM, runJob)
import Log qualified
import Options.Applicative
import Sync
import System.Exit (exitFailure)
import Workspace (displayWorkspaceError, listActiveUserEmails)

--------------------------------------------------------------------------------

data Options = Options
  { optSaEmail :: String,
    optSaPrivateKey :: String,
    optDelegatedUser :: String,
    optHostsGroupEmail :: String,
    optStaffGroupEmail :: String,
    optDryRun :: Bool
  }

optionsParser :: Parser Options
optionsParser =
  Options
    <$> strOption (long "sa-email" <> metavar "EMAIL" <> help "Service account email")
    <*> strOption (long "sa-private-key" <> metavar "KEY" <> help "RSA private key (PEM format)")
    <*> strOption (long "delegated-user" <> metavar "EMAIL" <> help "Google Workspace admin email to impersonate")
    <*> strOption (long "hosts-group-email" <> metavar "EMAIL" <> help "Email of the Hosts Google Group")
    <*> strOption (long "staff-group-email" <> metavar "EMAIL" <> help "Email of the Staff Google Group")
    <*> switch (long "dry-run" <> help "Dry run mode (no side effects)")

-- | One group and the plan for it.
data GroupRun = GroupRun
  { -- | The name of the group in the output, in capitals
    grLabel :: Text,
    -- | The email of the group
    grEmail :: Text,
    grPlan :: Plan
  }

main :: IO ()
main = do
  opts <- execParser (info (optionsParser <**> helper) (fullDesc <> progDesc "Sync the Staff and Hosts Google Groups"))
  runJob "sync-google-groups" $ do
    let ggConfig =
          GoogleGroupsConfig
            { ggSaEmail = Text.pack (optSaEmail opts),
              ggSaKey = Text.pack (optSaPrivateKey opts),
              ggDelegatedUser = Text.pack (optDelegatedUser opts)
            }
        staffGroup = Text.pack (optStaffGroupEmail opts)
        hostsGroup = Text.pack (optHostsGroupEmail opts)
        dryRun = optDryRun opts

    when dryRun $
      Log.logInfo "Running in dry-run mode" ()

    -- Acquire a single OAuth2 token for all API calls
    Log.logInfo "Acquiring Google API token" ()
    token <- orDie displayError =<< liftIO (acquireToken ggConfig)

    -- Read every source before the first write, so a failed read changes
    -- nothing.
    Log.logInfo "Fetching Workspace users" ()
    workspaceEmails <- keepValid "workspace" =<< orDie displayWorkspaceError =<< liftIO (listActiveUserEmails token)
    -- The delegated admin is a Workspace user, so an empty set means that
    -- the response is wrong. Stop before the plan removes every staff member.
    when (null workspaceEmails) $ do
      Log.logAttention "Workspace user list is empty" ()
      liftIO exitFailure
    Log.logInfo "Found Workspace users" $ Aeson.object ["count" .= length workspaceEmails]

    staffEmails <- keepValid "staff" =<< fetchEmails "staff" Database.fetchStaffEmails
    hosts <- keepValid "hosts" =<< fetchEmails "hosts" Database.fetchHostEmails

    staffMembers <- fetchMembers token "staff" staffGroup
    hostsMembers <- fetchMembers token "hosts" hostsGroup

    let staff = workspaceEmails <> staffEmails
        runs =
          [ GroupRun "STAFF" staffGroup (computePlan staffGroupManaged (staffGroupDesired staff) staffMembers),
            GroupRun "HOSTS" hostsGroup (computePlan hostsGroupManaged (hostsGroupDesired staff hosts) hostsMembers)
          ]

    mapM_ logDiff runs

    if dryRun
      then liftIO $ mapM_ printRun runs
      else do
        mapM_ (applyRun token) runs
        Log.logInfo "Sync complete" ()

--------------------------------------------------------------------------------
-- Reads
--------------------------------------------------------------------------------

-- | Run an email query, or die.
fetchEmails :: Text -> Hasql.Statement () [Text] -> JobM [Text]
fetchEmails name statement = do
  Log.logInfo "Fetching emails from database" $ Aeson.object ["set" .= name]
  execQuery statement >>= \case
    Left err -> do
      Log.logAttention "Database query failed" $ Aeson.object ["set" .= name, "error" .= show err]
      liftIO exitFailure
    Right es -> do
      Log.logInfo "Found emails in database" $ Aeson.object ["set" .= name, "count" .= length es]
      pure es

-- | Keep the valid emails of a source. The job reports each value that is
-- not a valid email and continues without it, so one bad value does not stop
-- the sync of the other emails.
keepValid ::
  -- | The name of the source in the log
  Text ->
  [Text] ->
  JobM (Set EmailAddress)
keepValid source texts = do
  let (invalid, valid) = validEmails texts
  for_ invalid $ \t ->
    Log.logAttention "Skipped an invalid email" $ Aeson.object ["source" .= source, "email" .= t]
  pure valid

-- | List the members of a group, or die. The job reports each member whose
-- email is not valid and leaves that member alone.
fetchMembers :: AccessToken -> Text -> Text -> JobM [GroupMember]
fetchMembers token name groupEmail = do
  Log.logInfo "Fetching Google Group members" $ Aeson.object ["group" .= name]
  (invalid, members) <- orDie displayError =<< liftIO (listGroupMembers token groupEmail)
  for_ invalid $ \t ->
    Log.logAttention "Skipped a member with an invalid email" $ Aeson.object ["group" .= name, "email" .= t]
  Log.logInfo "Found Google Group members" $ Aeson.object ["group" .= name, "count" .= length members]
  pure members

--------------------------------------------------------------------------------
-- Output
--------------------------------------------------------------------------------

logDiff :: GroupRun -> JobM ()
logDiff GroupRun {..} =
  Log.logInfo "Computed diff" $
    Aeson.object
      [ "group" .= Text.toLower grLabel,
        "to_add" .= length (planAdd grPlan),
        "to_change_role" .= length (planChangeRole grPlan),
        "to_remove" .= length (planRemove grPlan),
        "skipped" .= length (planSkipped grPlan)
      ]

-- | Print the plan of a group to stdout for dry-run output.
printRun :: GroupRun -> IO ()
printRun GroupRun {..} = do
  printSection [i|WOULD REMOVE FROM #{grLabel} GROUP|] (map (display . mrEmail) (planRemove grPlan))
  printSection [i|WOULD CHANGE ROLE IN #{grLabel} GROUP|] (map (withRole . first mrEmail) (planChangeRole grPlan))
  printSection [i|WOULD ADD TO #{grLabel} GROUP|] (map withRole (planAdd grPlan))
  printSection [i|SKIPPED IN #{grLabel} GROUP|] (map display (planSkipped grPlan))
  where
    withRole :: (EmailAddress, Role) -> Text
    withRole (email, role) = [i|#{display email} (#{roleText role})|]

-- | Print a titled section of emails to stdout for dry-run output.
printSection :: Text -> [Text] -> IO ()
printSection title items = do
  Text.putStrLn "========================================"
  Text.putStrLn title
  Text.putStrLn "========================================"
  if null items
    then Text.putStrLn "(none)"
    else mapM_ Text.putStrLn items
  Text.putStrLn ""

--------------------------------------------------------------------------------
-- Writes
--------------------------------------------------------------------------------

-- | Apply the plan of a group: removes, then role changes, then adds.
applyRun :: AccessToken -> GroupRun -> JobM ()
applyRun token GroupRun {..} = do
  mapM_ (removeMember token grEmail) (planRemove grPlan)
  mapM_ (uncurry (changeRole token grEmail)) (planChangeRole grPlan)
  mapM_ (uncurry (addMember token grEmail)) (planAdd grPlan)

removeMember :: (MonadIO m, Log.MonadLog m) => AccessToken -> Text -> MemberRef -> m ()
removeMember token groupEmail member = do
  let email = mrEmail member
  Log.logInfo "Removing member" $ Aeson.object ["group" .= groupEmail, "email" .= email]
  result <- liftIO $ removeGroupMember token groupEmail member
  case result of
    Right () -> Log.logInfo "Removed" $ Aeson.object ["group" .= groupEmail, "email" .= email]
    Left err -> Log.logAttention "Failed to remove member" $ Aeson.object ["group" .= groupEmail, "email" .= email, "error" .= displayError err]

changeRole :: (MonadIO m, Log.MonadLog m) => AccessToken -> Text -> MemberRef -> Role -> m ()
changeRole token groupEmail member role = do
  let email = mrEmail member
  Log.logInfo "Changing member role" $ Aeson.object ["group" .= groupEmail, "email" .= email, "role" .= roleText role]
  result <- liftIO $ setMemberRole token groupEmail member role
  case result of
    Right () -> Log.logInfo "Changed role" $ Aeson.object ["group" .= groupEmail, "email" .= email, "role" .= roleText role]
    Left err -> Log.logAttention "Failed to change member role" $ Aeson.object ["group" .= groupEmail, "email" .= email, "error" .= displayError err]

addMember :: (MonadIO m, Log.MonadLog m) => AccessToken -> Text -> EmailAddress -> Role -> m ()
addMember token groupEmail email role = do
  Log.logInfo "Adding member" $ Aeson.object ["group" .= groupEmail, "email" .= email, "role" .= roleText role]
  result <- liftIO $ addGroupMember token groupEmail email role
  case result of
    Right () -> Log.logInfo "Added" $ Aeson.object ["group" .= groupEmail, "email" .= email, "role" .= roleText role]
    Left err -> Log.logAttention "Failed to add member" $ Aeson.object ["group" .= groupEmail, "email" .= email, "error" .= displayError err]

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

-- | Unwrap an error or die.
orDie :: (MonadIO m, Log.MonadLog m) => (e -> Text) -> Either e a -> m a
orDie _ (Right a) = pure a
orDie render (Left err) = do
  Log.logAttention "Google API error" $ Aeson.object ["error" .= render err]
  liftIO exitFailure
