{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests for the rows that "Effects.Email.Send" writes to @email_sends@.
module Effects.Email.SendSpec where

--------------------------------------------------------------------------------

import Control.Concurrent.Async qualified as Async
import Control.Exception (SomeException)
import Control.Monad.Catch (MonadCatch, MonadThrow, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LT
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Effects.Database.Class (MonadDB (..), execStatement)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Effects.Email.Config (SmtpConfig (..))
import Effects.Email.Send (Email (..), record, send, sendAsyncWith)
import Hasql.Pool (UsageError (..))
import Log qualified
import Test.Database.Monad (TestDB, TestDBConfig, bracketConn, withTestDB)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "Effects.Email.Send" $ do
      it "writes a skipped row when SMTP is not configured" skipped
      it "writes a failed row when an async send fails" failedAsync
      it "writes a failed row and rethrows when a sync send fails" failedSync
      it "record survives a database failure" recordSurvivesDbFailure

--------------------------------------------------------------------------------
-- Fixtures

-- | An email to a recipient that no other test uses.
freshEmail :: IO Email
freshEmail = do
  token <- UUID.toText <$> nextRandom
  pure
    Email
      { emailTo = "host-" <> token <> "@example.com",
        emailSubject = "Subject " <> token,
        emailBody = LT.pack "Body",
        emailLabel = "send-spec"
      }

-- | A config with a port that refuses the connection at once.
closedPortConfig :: SmtpConfig
closedPortConfig =
  SmtpConfig
    { smtpServer = "127.0.0.1",
      smtpPort = 1,
      smtpUsername = "user",
      smtpPassword = "pass",
      smtpFromEmail = "from@example.com",
      smtpFromName = "KPBJ"
    }

-- | Read the rows for one recipient.
rowsFor :: Text -> TestDB [EmailSends.Model]
rowsFor recipient =
  execStatement (EmailSends.getPage Nothing Nothing (Just recipient) 1000 0) >>= \case
    Left err -> liftIO (expectationFailure (show err)) >> pure []
    Right rows -> pure (filter ((== recipient) . EmailSends.mRecipient) rows)

--------------------------------------------------------------------------------
-- Tests

skipped :: TestDBConfig -> IO ()
skipped cfg = do
  email <- freshEmail
  bracketConn cfg $ do
    sendAsyncWith Nothing email >>= liftIO . Async.wait
    rows <- rowsFor (emailTo email)
    liftIO $ case rows of
      [row] -> do
        EmailSends.mStatus row `shouldBe` EmailSends.Skipped
        EmailSends.mLabel row `shouldBe` emailLabel email
        EmailSends.mSubject row `shouldBe` emailSubject email
        EmailSends.mError row `shouldBe` Nothing
      other -> expectationFailure ("expected one row, got " <> show (length other))

failedAsync :: TestDBConfig -> IO ()
failedAsync cfg = do
  email <- freshEmail
  bracketConn cfg $ do
    sendAsyncWith (Just closedPortConfig) email >>= liftIO . Async.wait
    rows <- rowsFor (emailTo email)
    liftIO $ case rows of
      [row] -> do
        EmailSends.mStatus row `shouldBe` EmailSends.Failed
        EmailSends.mLabel row `shouldBe` emailLabel email
        case EmailSends.mError row of
          Just msg | not (Text.null msg) -> pure ()
          other -> expectationFailure ("expected error text, got " <> show other)
      other -> expectationFailure ("expected one row, got " <> show (length other))

failedSync :: TestDBConfig -> IO ()
failedSync cfg = do
  email <- freshEmail
  bracketConn cfg $ do
    result <- try (send closedPortConfig email)
    liftIO $ case result of
      Left (_ :: SomeException) -> pure ()
      Right () -> expectationFailure "expected send to throw"
    rows <- rowsFor (emailTo email)
    liftIO $ map EmailSends.mStatus rows `shouldBe` [EmailSends.Failed]

recordSurvivesDbFailure :: TestDBConfig -> IO ()
recordSurvivesDbFailure _cfg = do
  email <- freshEmail
  levels <- newIORef []
  logger <- Log.mkLogger "send-spec" (\msg -> modifyIORef levels (Log.lmLevel msg :))
  result <-
    try
      ( Log.runLogT "send-spec" logger Log.defaultLogLevel $
          runFailingDB (record email EmailSends.Sent Nothing)
      )
  Log.waitForLogger logger
  case result of
    Left (e :: SomeException) -> expectationFailure ("record threw: " <> show e)
    Right () -> pure ()
  logged <- readIORef levels
  logged `shouldBe` [Log.LogAttention]

--------------------------------------------------------------------------------
-- Monads

-- | A monad whose database calls always fail.
newtype FailingDB a = FailingDB {runFailingDB :: Log.LogT IO a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadThrow, MonadCatch, Log.MonadLog)

instance MonadDB FailingDB where
  runDB _ = pure (Left AcquisitionTimeoutUsageError)
  runDBTransaction _ = pure (Left AcquisitionTimeoutUsageError)
