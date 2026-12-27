{-# LANGUAGE QuasiQuotes #-}

module Main (main) where

--------------------------------------------------------------------------------

import Control.Exception (SomeException)
import Control.Monad.Catch qualified as Catch
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Functor ((<&>))
import Data.Int (Int32)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Text.Lazy qualified as LT
import Data.Time (TimeOfDay, defaultTimeLocale, formatTime)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Email.Config (SmtpConfig, loadSmtpConfig)
import Effects.Email.Send qualified as Email
import Effects.Notifications (EpisodeMissingData (..), Notification (..), notify, toUser)
import Job (JobM, runJob)
import Log qualified
import Options.Applicative
import OrphanInstances.DayOfWeek ()
import System.Exit (exitFailure)

--------------------------------------------------------------------------------

data Options = Options
  { optDays :: [Int32],
    optDryRun :: Bool
  }

optionsParser :: Parser Options
optionsParser =
  Options
    <$> ( many
            ( option
                auto
                ( long "days"
                    <> metavar "N"
                    <> help "Days ahead to check (repeatable, default: 5 3 1)"
                )
            )
            <&> \case
              [] -> [5, 3, 1]
              ds -> ds
        )
    <*> switch
      ( long "dry-run"
          <> help "Print what would be sent without sending emails or creating notifications"
      )

main :: IO ()
main = do
  opts <- execParser (info (optionsParser <**> helper) (fullDesc <> progDesc "Check for shows with upcoming episodes missing audio. Send an email and create a dashboard notification for each host"))
  runJob "episode-check" $
    if optDryRun opts
      then mapM_ runDryRun (optDays opts)
      else runNotify (optDays opts)

--------------------------------------------------------------------------------
-- Query

queryHosts :: Int32 -> JobM (Maybe [ShowSchedule.HostMissingEpisode])
queryHosts days =
  execQuery (ShowSchedule.getHostsMissingEpisodesOnDay days) >>= \case
    Left err -> do
      Log.logAttention "Session error" $ Aeson.object ["error" .= show err]
      liftIO exitFailure
    Right [] -> do
      Log.logInfo "No hosts to notify" $ Aeson.object ["days" .= days]
      pure Nothing
    Right hosts ->
      pure (Just hosts)

--------------------------------------------------------------------------------
-- Dry run (log only)

runDryRun :: Int32 -> JobM ()
runDryRun days = do
  Log.logInfo "DRY RUN. The job sends no email and creates no notification." ()
  queryHosts days >>= \case
    Nothing -> pure ()
    Just hosts -> do
      Log.logInfo "Would send notifications" $ Aeson.object ["count" .= length hosts]
      mapM_ printHostNotification hosts

printHostNotification :: (Log.MonadLog m) => ShowSchedule.HostMissingEpisode -> m ()
printHostNotification ep =
  Log.logInfo "Would notify host" $
    Aeson.object
      [ "to" .= ShowSchedule.hmeHostEmail ep,
        "show" .= ShowSchedule.hmeShowTitle ep,
        "date" .= formatTime defaultTimeLocale "%Y-%m-%d" (ShowSchedule.hmeShowDate ep),
        "day" .= display (ShowSchedule.hmeDayOfWeek ep),
        "start" .= formatTime defaultTimeLocale "%l:%M %p" (ShowSchedule.hmeStartTime ep),
        "end" .= formatTime defaultTimeLocale "%l:%M %p" (ShowSchedule.hmeEndTime ep),
        "notification" .= True
      ]

--------------------------------------------------------------------------------
-- Notify (create notifications and send emails)

-- | Create the dashboard notifications, and send the emails when SMTP is
-- configured. The notifications do not need SMTP. With no SMTP config, the
-- job creates the notifications and then exits with failure.
runNotify :: [Int32] -> JobM ()
runNotify daysList = do
  mSmtpConfig <- liftIO loadSmtpConfig
  totalFailures <- sum <$> mapM (runNotifyForDay mSmtpConfig) daysList
  case mSmtpConfig of
    Nothing -> do
      Log.logAttention "SMTP not configured. The job created the notifications and sent no email." ()
      liftIO exitFailure
    Just _
      | totalFailures > 0 -> do
          Log.logAttention "Some notifications failed" $ Aeson.object ["failed" .= totalFailures]
          liftIO exitFailure
      | otherwise -> Log.logInfo "All notifications sent successfully" ()

-- | Notify the hosts for one day. The result is the number of emails that
-- failed.
runNotifyForDay :: Maybe SmtpConfig -> Int32 -> JobM Int
runNotifyForDay mSmtpConfig days =
  queryHosts days >>= \case
    Nothing -> pure 0
    Just hosts -> do
      Log.logInfo "Sending notifications" $ Aeson.object ["days" .= days, "count" .= length hosts]
      mapM_ notifyHost hosts
      case mSmtpConfig of
        Nothing -> pure 0
        Just smtpConfig -> do
          results <- mapM (sendHostEmail smtpConfig days) hosts
          pure $ length (filter not results)

-- | Create the dashboard notification for one host.
notifyHost :: ShowSchedule.HostMissingEpisode -> JobM ()
notifyHost ep = notify (toUser (ShowSchedule.hmeUserId ep)) (episodeMissing ep)

-- | Send the reminder email to one host. The result is false when the email
-- failed.
sendHostEmail :: SmtpConfig -> Int32 -> ShowSchedule.HostMissingEpisode -> JobM Bool
sendHostEmail config days ep = do
  let email = buildEpisodeReminderEmail days ep
  result <- Catch.try (Email.send config email)
  case result of
    Left (e :: SomeException) -> do
      Log.logAttention "Failed to send notification" $
        Aeson.object
          [ "to" .= ShowSchedule.hmeHostEmail ep,
            "error" .= show e
          ]
      pure False
    Right () -> do
      Log.logInfo "Sent reminder" $
        Aeson.object
          [ "to" .= ShowSchedule.hmeHostEmail ep,
            "show" .= ShowSchedule.hmeShowTitle ep
          ]
      pure True

-- | The dashboard notification for one reminder.
episodeMissing :: ShowSchedule.HostMissingEpisode -> Notification
episodeMissing ep =
  EpisodeMissing
    EpisodeMissingData
      { emdShowTitle = ShowSchedule.hmeShowTitle ep,
        emdShowSlug = ShowSchedule.hmeShowSlug ep,
        emdShowDate = ShowSchedule.hmeShowDate ep,
        emdStartTime = ShowSchedule.hmeStartTime ep
      }

--------------------------------------------------------------------------------
-- Email template

buildEpisodeReminderEmail :: Int32 -> ShowSchedule.HostMissingEpisode -> Email.Email
buildEpisodeReminderEmail days ep =
  let hostName = ShowSchedule.hmeHostDisplayName ep
      showTitle = ShowSchedule.hmeShowTitle ep
      dateStr = Text.pack $ formatTime defaultTimeLocale "%B %e, %Y" (ShowSchedule.hmeShowDate ep)
      dayName = display (ShowSchedule.hmeDayOfWeek ep)
      startStr = formatTimeOfDay (ShowSchedule.hmeStartTime ep)
      endStr = formatTimeOfDay (ShowSchedule.hmeEndTime ep)
      (urgencyTag, timeLeft, greeting) = case days of
        1 -> ("URGENT: " :: Text, "TOMORROW" :: Text, [i|This is a final reminder — your show "#{showTitle}" airs TOMORROW,|] :: Text)
        3 -> ("Reminder: ", "in 3 days", [i|Just a reminder — your show "#{showTitle}" is coming up in 3 days,|])
        _ -> ("Heads up: ", [i|in #{days} days|], [i|Your show "#{showTitle}" is scheduled to air in #{days} days,|])
   in Email.Email
        { Email.emailTo = ShowSchedule.hmeHostEmail ep,
          Email.emailSubject = urgencyTag <> showTitle <> " - KPBJ 95.9FM",
          Email.emailBody =
            LT.fromStrict
              [i|
================================================================
                  KPBJ 95.9FM COMMUNITY RADIO
================================================================

Hey #{hostName},

#{greeting}
on #{dateStr} (#{dayName} #{startStr} - #{endStr} PT), and we
don't have an episode uploaded yet.

Your episode airs #{timeLeft}. Please upload as soon as you can.

UPLOAD YOUR EPISODE
-------------------
Head to your host dashboard to upload:

https://stream.kpbj.fm/dashboard/host

NEED HELP?
----------
Questions? Reach out to station staff.

Discord: https://discord.gg/Pt5pnK7X
Email: contact@kpbj.fm

--
The KPBJ Team
https://kpbj.fm

================================================================
|],
          Email.emailLabel = "episode-reminder"
        }

-- | Format a TimeOfDay as "8:00 PM"
formatTimeOfDay :: TimeOfDay -> Text
formatTimeOfDay = Text.pack . formatTime defaultTimeLocale "%l:%M %p"
