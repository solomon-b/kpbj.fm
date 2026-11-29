{-# LANGUAGE QuasiQuotes #-}

module Effects.Database.Tables.EmailSendsSpec where

--------------------------------------------------------------------------------

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.EmailSends qualified as UUT
import Hasql.Interpolate (interp, sql)
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Hedgehog (PropertyT, (===))
import Hedgehog.Internal.Property (forAllT)
import Test.Database.Monad (TestDBConfig, bracketConn, withTestDB)
import Test.Database.Property (act, arrange, assert, runs)
import Test.Database.Property.Assert (assertRight)
import Test.Gen.Tables.EmailSends (emailSendInsertGen)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "Effects.Database.Tables.EmailSends" $ do
      describe "insert and getPage" $ do
        runs 10 . it "reads an inserted row back" $
          hedgehog . prop_insertRoundTrip
        runs 3 . it "reads back an error of 5000 characters with line breaks" $
          hedgehog . prop_longError
      describe "statusText and parseStatus" $
        runs 1 . it "round-trip and reject unknown text" $
          hedgehog . const prop_statusText
      describe "getPage, countAll, and getLabels" $ do
        runs 3 . it "filter by label and status" $
          hedgehog . prop_filters
        runs 3 . it "search the recipient and the subject" $
          hedgehog . prop_search
      describe "getCounts" $
        runs 3 . it "counts the rows of the last 24 hours and the last 7 days" $
          hedgehog . prop_counts

--------------------------------------------------------------------------------

-- | The first row of the newest page has the fields of the insert.
prop_insertRoundTrip :: TestDBConfig -> PropertyT IO ()
prop_insertRoundTrip cfg = do
  arrange (bracketConn cfg) $ do
    template <- forAllT emailSendInsertGen
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        TRX.statement () (UUT.insert template)
        page <- TRX.statement () (UUT.getPage Nothing Nothing Nothing 10 0)
        TRX.condemn
        pure page

      assert $ do
        page <- assertRight result
        fmap fields page === [fields' template]
  where
    fields model = (UUT.mLabel model, UUT.mRecipient model, UUT.mSubject model, UUT.mStatus model, UUT.mError model)
    fields' template = (UUT.iLabel template, UUT.iRecipient template, UUT.iSubject template, UUT.iStatus template, UUT.iError template)

-- | A long error with line breaks reads back unchanged.
prop_longError :: TestDBConfig -> PropertyT IO ()
prop_longError cfg = do
  arrange (bracketConn cfg) $ do
    template <- (\base -> base {UUT.iStatus = UUT.Failed, UUT.iError = Just longError}) <$> forAllT emailSendInsertGen
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        TRX.statement () (UUT.insert template)
        page <- TRX.statement () (UUT.getPage Nothing Nothing Nothing 10 0)
        TRX.condemn
        pure page

      assert $ do
        page <- assertRight result
        fmap UUT.mError page === [Just longError]
        Text.length longError === 5000
  where
    longError :: Text
    longError = Text.take 5000 (Text.replicate 200 "error line of the mailer\r\n")

-- | Every status has its own text, and other text is not a status.
prop_statusText :: PropertyT IO ()
prop_statusText = do
  forM_ [minBound .. maxBound] $ \status ->
    UUT.parseStatus (UUT.statusText status) === Just status
  UUT.parseStatus "bogus" === Nothing

-- | Three rows show how the filters, the count, and the labels behave.
prop_filters :: TestDBConfig -> PropertyT IO ()
prop_filters cfg = do
  arrange (bracketConn cfg) $ do
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        forM_
          [ ("verification", UUT.Sent),
            ("verification", UUT.Failed),
            ("password-reset", UUT.Sent)
          ]
          $ \(label, status) -> TRX.statement () (UUT.insert (row label status))
        byLabel <- TRX.statement () (UUT.getPage (Just "verification") Nothing Nothing 10 0)
        byStatus <- TRX.statement () (UUT.getPage Nothing (Just UUT.Sent) Nothing 10 0)
        byBoth <- TRX.statement () (UUT.getPage (Just "verification") (Just UUT.Failed) Nothing 10 0)
        countLabel <- TRX.statement () (UUT.countAll (Just "verification") Nothing Nothing)
        countStatus <- TRX.statement () (UUT.countAll Nothing (Just UUT.Sent) Nothing)
        countBoth <- TRX.statement () (UUT.countAll (Just "verification") (Just UUT.Failed) Nothing)
        labels <- TRX.statement () UUT.getLabels
        TRX.condemn
        pure (length byLabel, length byStatus, length byBoth, countLabel, countStatus, countBoth, labels)

      assert $ do
        (byLabel, byStatus, byBoth, countLabel, countStatus, countBoth, labels) <- assertRight result
        byLabel === 2
        byStatus === 2
        byBoth === 1
        countLabel === 2
        countStatus === 2
        countBoth === 1
        labels === ["password-reset", "verification"]
  where
    row label status =
      UUT.Insert
        { UUT.iLabel = label,
          UUT.iRecipient = "listener@example.com",
          UUT.iSubject = "Subject",
          UUT.iStatus = status,
          UUT.iError = Nothing
        }

-- | The search matches a part of the recipient or of the subject, and it
-- ignores case. It combines with the other filters.
prop_search :: TestDBConfig -> PropertyT IO ()
prop_search cfg = do
  arrange (bracketConn cfg) $ do
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        forM_
          [ ("verification", "ana@example.com", "Verify your email address"),
            ("password-reset", "bo@example.com", "Reset your KPBJ password"),
            ("order-confirmation", "Ana.Lopez@example.org", "Your KPBJ order")
          ]
          $ \(label, recipient, subject) -> TRX.statement () (UUT.insert (row label recipient subject))
        byRecipient <- TRX.statement () (UUT.getPage Nothing Nothing (Just "ANA") 10 0)
        bySubject <- TRX.statement () (UUT.getPage Nothing Nothing (Just "kpbj") 10 0)
        withLabel <- TRX.statement () (UUT.getPage (Just "verification") Nothing (Just "ana") 10 0)
        noMatch <- TRX.statement () (UUT.getPage Nothing Nothing (Just "nobody") 10 0)
        countRecipient <- TRX.statement () (UUT.countAll Nothing Nothing (Just "ANA"))
        TRX.condemn
        pure (length byRecipient, length bySubject, length withLabel, length noMatch, countRecipient)

      assert $ do
        (byRecipient, bySubject, withLabel, noMatch, countRecipient) <- assertRight result
        byRecipient === 2
        bySubject === 2
        withLabel === 1
        noMatch === 0
        countRecipient === 2
  where
    row label recipient subject =
      UUT.Insert
        { UUT.iLabel = label,
          UUT.iRecipient = recipient,
          UUT.iSubject = subject,
          UUT.iStatus = UUT.Sent,
          UUT.iError = Nothing
        }

-- | Rows 1 hour, 3 days, and 8 days before now count as 1 in the last 24
-- hours and 2 in the last 7 days. The row of 8 days is out of range.
prop_counts :: TestDBConfig -> PropertyT IO ()
prop_counts cfg = do
  arrange (bracketConn cfg) $ do
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        forM_ [hours 1, hours (3 * 24), hours (8 * 24)] insertSent
        counts <- TRX.statement () (UUT.getCounts now)
        TRX.condemn
        pure counts

      assert $ do
        counts <- assertRight result
        counts === [UUT.CountRow "verification" UUT.Sent 1 2]
  where
    now = UTCTime (fromGregorian 2026 11 28) 43200
    hours :: Int -> UTCTime
    hours n = addUTCTime (negate (fromIntegral (n * 3600))) now
    insertSent :: UTCTime -> TRX.Transaction ()
    insertSent finishedAt =
      TRX.statement () $
        interp
          False
          [sql|
            INSERT INTO email_sends (label, recipient, subject, status, finished_at)
            VALUES ('verification', 'listener@example.com', 'Subject', 'sent', #{finishedAt})
          |]
