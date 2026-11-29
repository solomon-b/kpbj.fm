module Test.Gen.Tables.EmailSends where

--------------------------------------------------------------------------------

import Effects.Database.Tables.EmailSends qualified as EmailSends
import Hedgehog (MonadGen)
import Hedgehog.Gen qualified as Gen
import Test.Gen.Text (genShortText, genText)

--------------------------------------------------------------------------------

emailSendInsertGen :: (MonadGen m) => m EmailSends.Insert
emailSendInsertGen = do
  label <- genShortText
  recipient <- (<> "@example.com") <$> genShortText
  subject <- genText
  status <- Gen.enumBounded
  err <- Gen.maybe genText
  pure
    EmailSends.Insert
      { iLabel = label,
        iRecipient = recipient,
        iSubject = subject,
        iStatus = status,
        iError = err
      }
