{-# LANGUAGE QuasiQuotes #-}

-- | Email sending effect.
--
-- Provides a unified interface for sending emails via SMTP. When SMTP is not
-- configured (development mode), emails are logged to console instead.
--
-- Each send leaves one row in @email_sends@. The row has the status of the
-- send and the error text, if any. The status @timeout@ means "unknown". The
-- mail server may still have accepted the email. A failed insert writes a log
-- line and never changes the result of the send.
--
-- The functions need 'MonadDB' and 'MonadLog'. 'sendAsync' also needs
-- 'MonadUnliftIO' and a 'MonadReader' environment with
-- 'Has (Maybe SmtpConfig)'.
--
-- To send an email, build an 'Email' value and pass it to 'sendAsync'.
module Effects.Email.Send
  ( -- * Email Type
    Email (..),

    -- * Sending
    send,
    sendAsync,
    sendAsyncWith,
    sendMail,

    -- * Records
    record,

    -- * MIME Construction
    buildMail,
  )
where

--------------------------------------------------------------------------------

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async)
import Control.Concurrent.Async qualified as Async
import Control.Exception (SomeAsyncException, SomeException, catch, fromException, throwIO, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Control.Monad.Reader (MonadReader, asks)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Has qualified as Has
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LT
import Effects.Database.Class (MonadDB, execStatement)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Effects.Email.Config (SmtpConfig (..))
import Log qualified
import Network.Mail.Mime qualified as Mime
import Network.Mail.SMTP qualified as SMTP

--------------------------------------------------------------------------------

-- | A fully-described, ready-to-send email.
data Email = Email
  { -- | Recipient email address
    emailTo :: Text,
    -- | Subject line
    emailSubject :: Text,
    -- | Plain text body
    emailBody :: LT.Text,
    -- | Label for logging (e.g., "verification", "password-reset")
    emailLabel :: Text
  }
  deriving stock (Show, Eq)

--------------------------------------------------------------------------------

-- | Send an email asynchronously (fire-and-forget).
--
-- Reads SMTP configuration from the environment via 'Has':
--
--   * Configured: sends via SMTP with 30s timeout, logs success/failure
--   * Not configured (dev): logs the email to console
--
-- Both cases write a row to @email_sends@.
sendAsync ::
  (MonadUnliftIO m, MonadDB m, MonadReader r m, Has.Has (Maybe SmtpConfig) r, Log.MonadLog m) =>
  Email ->
  m ()
sendAsync email = do
  config <- asks Has.getter
  void (sendAsyncWith config email)

-- | The body of 'sendAsync' after it reads the config.
--
-- It returns the 'Async' of the send thread so that a test can wait for it.
sendAsyncWith ::
  (MonadUnliftIO m, MonadDB m, Log.MonadLog m) =>
  -- | The SMTP config, or 'Nothing' when SMTP is not configured
  Maybe SmtpConfig ->
  Email ->
  m (Async ())
sendAsyncWith Nothing email = do
  Log.logInfo [i|Email skipped (SMTP not configured): #{emailLabel email}|] (emailTo email)
  record email EmailSends.Skipped Nothing
  liftIO (Async.async (pure ()))
sendAsyncWith (Just config) email = do
  let mail = buildMail config email
  Log.logInfo [i|Queuing #{emailLabel email} email|] (emailTo email)
  withRunInIO $ \runInIO ->
    Async.async $
      runInIO (deliver mail) `catch` \(e :: SomeException) ->
        -- A cancel must stop the thread. Any other error ends in a log line.
        if isAsyncException e
          then throwIO e
          else
            runInIO $
              Log.logAttention [i|Unexpected error after sending #{emailLabel email} email: #{show e}|] (emailTo email)
  where
    deliver mail = do
      result <- liftIO $ Async.race (threadDelay (30 * 1000000)) (try $ sendMail config mail)
      case result of
        Left () -> do
          Log.logAttention [i|Timeout sending #{emailLabel email} email|] (emailTo email)
          record email EmailSends.Timeout Nothing
        Right (Left (e :: SomeException)) -> do
          Log.logAttention [i|Failed sending #{emailLabel email} email: #{show e}|] (emailTo email)
          record email EmailSends.Failed (Just (Text.pack (show e)))
        Right (Right ()) -> do
          Log.logInfo [i|Sent #{emailLabel email} email|] (emailTo email)
          record email EmailSends.Sent Nothing

-- | Send an email synchronously.
--
-- Builds and sends the email in the current thread. Suitable for batch jobs
-- where you want to ensure delivery before the process exits. The send writes
-- a row to @email_sends@. When the send fails, the function rethrows the
-- exception after it writes the row.
send ::
  (MonadDB m, Log.MonadLog m) =>
  SmtpConfig ->
  Email ->
  m ()
send config email =
  liftIO (try (sendMail config (buildMail config email))) >>= \case
    Right () -> record email EmailSends.Sent Nothing
    Left (e :: SomeException)
      -- An interrupt writes no row. Any other error writes a failed row.
      | isAsyncException e -> liftIO (throwIO e)
      | otherwise -> do
          record email EmailSends.Failed (Just (Text.pack (show e)))
          liftIO (throwIO e)

-- | Whether an exception is asynchronous, such as a cancel or an interrupt.
isAsyncException :: SomeException -> Bool
isAsyncException e = case fromException e of
  Just (_ :: SomeAsyncException) -> True
  Nothing -> False

--------------------------------------------------------------------------------

-- | Insert one row for a finished send.
--
-- A failed insert writes a 'Log.logAttention' line and returns.
record ::
  (MonadDB m, Log.MonadLog m) =>
  Email ->
  EmailSends.Status ->
  -- | The error text, if the send failed
  Maybe Text ->
  m ()
record Email {..} status mError =
  execStatement insertStatement >>= \case
    Right () -> pure ()
    Left err ->
      Log.logAttention "Failed to record email send" $
        Aeson.object
          [ "label" .= emailLabel,
            "to" .= emailTo,
            "status" .= EmailSends.statusText status,
            "error" .= show err
          ]
  where
    insertStatement =
      EmailSends.insert
        EmailSends.Insert
          { EmailSends.iLabel = emailLabel,
            EmailSends.iRecipient = emailTo,
            EmailSends.iSubject = emailSubject,
            EmailSends.iStatus = status,
            EmailSends.iError = mError
          }

--------------------------------------------------------------------------------

-- | Build a 'Mime.Mail' value from SMTP config and an 'Email'.
buildMail :: SmtpConfig -> Email -> Mime.Mail
buildMail SmtpConfig {..} Email {..} =
  Mime.Mail
    { Mime.mailFrom = Mime.Address (Just smtpFromName) smtpFromEmail,
      Mime.mailTo = [Mime.Address Nothing emailTo],
      Mime.mailCc = [],
      Mime.mailBcc = [],
      Mime.mailHeaders = [("Subject", emailSubject)],
      Mime.mailParts = [[Mime.plainPart emailBody]]
    }

-- | Send email using SMTP with the given configuration.
--
-- Uses STARTTLS for port 587, implicit TLS for port 465.
sendMail :: SmtpConfig -> Mime.Mail -> IO ()
sendMail SmtpConfig {..}
  | smtpPort == 465 =
      SMTP.sendMailWithLoginTLS'
        (Text.unpack smtpServer)
        (fromIntegral smtpPort)
        (Text.unpack smtpUsername)
        (Text.unpack smtpPassword)
  | otherwise =
      SMTP.sendMailWithLoginSTARTTLS'
        (Text.unpack smtpServer)
        (fromIntegral smtpPort)
        (Text.unpack smtpUsername)
        (Text.unpack smtpPassword)
