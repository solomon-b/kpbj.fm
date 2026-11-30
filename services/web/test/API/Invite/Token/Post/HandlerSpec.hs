module API.Invite.Token.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.Invite.Token.Post.Handler (OnboardResult (..), action)
import API.Invite.Token.Post.Route (InviteOnboardingForm (..))
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, DayOfWeek (..), TimeOfDay (..), addDays, getCurrentTime)
import Domain.Types.Timezone (pacificDay)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.HostInvitation qualified as HostInvitation
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Servant.Multipart (FromMultipart (..), Input (..), Mem, MultipartData (..))
import Test.Database.Helpers (unwrapInsert)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Gen.EmailAddress (mkEmailAddressUnsafe)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Invite.Token.Post.Handler.action" $ do
      it "a future start date sets effective_from to that date" $ \cfg -> do
        today <- todayPacific
        let startsOn = addDays 14 today
        -- The outgoing show holds the slot until the start date.
        bookShowUntil cfg Friday (TimeOfDay 20 0 0) (TimeOfDay 22 0 0) startsOn
        token <- insertInvitation cfg "future-start" (slotJson "friday" "20:00" 120) startsOn
        result <- runClaim cfg token "future-start" "Fresh Friday Show"
        effectiveFrom <- expectEffectiveFrom cfg result
        effectiveFrom `shouldBe` [startsOn]

      it "a past start date sets effective_from to today" $ \cfg -> do
        today <- todayPacific
        token <- insertInvitation cfg "past-start" (slotJson "saturday" "20:00" 120) (addDays (-10) today)
        result <- runClaim cfg token "past-start" "Late Saturday Show"
        effectiveFrom <- expectEffectiveFrom cfg result
        effectiveFrom `shouldBe` [today]

      it "rejects a submission whose email differs from the invitation recipient" $ \cfg -> do
        today <- todayPacific
        token <- insertInvitation cfg "bound-email" (slotJson "sunday" "20:00" 120) (addDays 14 today)
        result <- runClaimWithEmail cfg token "someone-else@example.com" "bound-email" "Wrong Email Show"
        case result of
          Left (ValidationError msg) ->
            msg
              `shouldBe` "This invitation is bound to a different email address. Contact staff if the recipient needs to be changed."
          Left err -> expectationFailure $ "Expected a validation error, got " <> show err
          Right _ -> expectationFailure "Expected a validation error, got success"
        -- The invitation stays pending, so the real recipient can still claim it.
        mInvitation <- bracketAppM cfg $ execQuery (HostInvitation.getByToken token)
        case mInvitation of
          Right (Just invitation) -> HostInvitation.hiStatus invitation `shouldBe` HostInvitation.Pending
          other -> expectationFailure $ "Expected the pending invitation, got " <> show other

      it "rejects a submission with no agreement to the terms" $ \cfg -> do
        today <- todayPacific
        token <- insertInvitation cfg "no-terms" (slotJson "monday" "20:00" 120) (addDays 14 today)
        let form = (claimForm "no-terms@example.com" "no-terms" "No Terms Show") {iofTerms = False}
        result <- runClaimForm cfg token form
        expectClaimRefused cfg token "no-terms@example.com" result "You must agree to the Terms of Service and the Privacy Policy."

      it "rejects a confirmation that is not the same as the password" $ \cfg -> do
        today <- todayPacific
        token <- insertInvitation cfg "mismatch" (slotJson "tuesday" "20:00" 120) (addDays 14 today)
        let form = (claimForm "mismatch@example.com" "mismatch" "Mismatch Show") {iofConfirmPassword = "another-long-password"}
        result <- runClaimForm cfg token form
        expectClaimRefused cfg token "mismatch@example.com" result "Passwords do not match."

      it "gives the reason from the policy for a password that the policy refuses" $ \cfg -> do
        today <- todayPacific
        token <- insertInvitation cfg "too-long" (slotJson "wednesday" "20:00" 120) (addDays 14 today)
        -- The password has 8 characters or more, but it is longer than the policy permits.
        let tooLong = Text.replicate 200 "a"
            form = (claimForm "too-long@example.com" "too-long" "Too Long Show") {iofPassword = tooLong, iofConfirmPassword = tooLong}
        result <- runClaimForm cfg token form
        case result of
          Left (ValidationError msg) -> msg `shouldSatisfy` Text.isPrefixOf "Password is invalid: "
          Left err -> expectationFailure $ "Expected a validation error, got " <> show err
          Right _ -> expectationFailure "Expected a validation error, got success"

      describe "form decoder" $ do
        it "reads the confirmation and the terms box" $ \_cfg ->
          case decodeClaim [("confirm_password", "a-long-password"), ("terms", "on")] of
            Right form -> do
              iofConfirmPassword form `shouldBe` "a-long-password"
              iofTerms form `shouldBe` True
              iofNewsletter form `shouldBe` False
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> message

        it "decodes a form with no confirmation and no terms box, so that the handler can refuse it" $ \_cfg ->
          case decodeClaim [] of
            Right form -> do
              iofConfirmPassword form `shouldBe` ""
              iofTerms form `shouldBe` False
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> message

        it "reads a terms value that is not the value of a checked box as no agreement" $ \_cfg ->
          case decodeClaim [("terms", "false")] of
            Right form -> iofTerms form `shouldBe` False
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> message

--------------------------------------------------------------------------------
-- Helpers

-- | Today, as a Pacific date.
todayPacific :: IO Day
todayPacific = pacificDay <$> getCurrentTime

-- | One weekly schedule slot in the JSON shape the invitation form submits.
slotJson :: Text -> Text -> Int -> Aeson.Value
slotJson day start duration =
  Aeson.toJSON
    [ Aeson.object
        [ "dayOfWeek" .= day,
          "weeksOfMonth" .= ([1, 2, 3, 4, 5] :: [Int]),
          "startTime" .= start,
          "duration" .= duration
        ]
    ]

-- | Insert a pending invitation for @<name>@example.com@ with this start date.
insertInvitation :: TestDBConfig -> Text -> Aeson.Value -> Day -> IO HostInvitation.Token
insertInvitation cfg name json startsOn = do
  userInsert <- mkUserInsert (name <> "-staff") UserMetadata.Staff
  token <- HostInvitation.generateInviteCode
  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      (userModel, _) <- setupUserModels userInsert
      _ <-
        unwrapInsert $
          HostInvitation.insert
            HostInvitation.Insert
              { HostInvitation.iToken = token,
                HostInvitation.iScheduleData = json,
                HostInvitation.iRecipientEmail = mkEmailAddressUnsafe (name <> "@example.com"),
                HostInvitation.iCreatedBy = User.mId userModel,
                HostInvitation.iStartsOn = startsOn
              }
      pure ()
    liftIO $ expectSetupRight dbResult
  pure token

-- | Submit the onboarding form for this invitation.
runClaim :: TestDBConfig -> HostInvitation.Token -> Text -> Text -> IO (Either HandlerError OnboardResult)
runClaim cfg token name =
  runClaimWithEmail cfg token (name <> "@example.com") name

-- | Submit the onboarding form for this invitation with this email.
runClaimWithEmail :: TestDBConfig -> HostInvitation.Token -> Text -> Text -> Text -> IO (Either HandlerError OnboardResult)
runClaimWithEmail cfg token email name showTitle =
  runClaimForm cfg token (claimForm email name showTitle)

-- | Submit this onboarding form for this invitation.
runClaimForm :: TestDBConfig -> HostInvitation.Token -> InviteOnboardingForm -> IO (Either HandlerError OnboardResult)
runClaimForm cfg token form =
  bracketAppM cfg $ runExceptT $ action token form

-- | Decode a multipart onboarding form that has the required fields and
-- these other fields.
decodeClaim :: [(Text, Text)] -> Either String InviteOnboardingForm
decodeClaim extra =
  fromMultipart @Mem $
    MultipartData
      { inputs =
          uncurry Input
            <$> [ ("full_name", "Test Host"),
                  ("email", "decode@example.com"),
                  ("display_name", "decode"),
                  ("password", "a-long-password"),
                  ("show_title", "Decode Show")
                ]
              <> extra,
        files = []
      }

-- | A valid onboarding form with this email, display name, and show title.
claimForm :: Text -> Text -> Text -> InviteOnboardingForm
claimForm email name showTitle =
  InviteOnboardingForm
    { iofFullName = "Test Host",
      iofEmail = mkEmailAddressUnsafe email,
      iofDisplayName = name,
      iofPassword = "a-long-password",
      iofConfirmPassword = "a-long-password",
      iofNewsletter = False,
      iofTerms = True,
      iofShowTitle = showTitle,
      iofShowDescription = "",
      iofShowTags = Nothing,
      iofShowLogo = Nothing
    }

-- | Expect that the claim is refused with this message, and that the
-- invitation stays pending and no user has this address.
expectClaimRefused :: TestDBConfig -> HostInvitation.Token -> Text -> Either HandlerError OnboardResult -> Text -> IO ()
expectClaimRefused cfg token email result message = do
  case result of
    Left (ValidationError msg) -> msg `shouldBe` message
    Left err -> expectationFailure $ "Expected a validation error, got " <> show err
    Right _ -> expectationFailure "Expected a validation error, got success"
  (mInvitation, mUser) <- bracketAppM cfg $ do
    invitation <- execQuery (HostInvitation.getByToken token)
    user <- execQuery (User.getUserByEmail (mkEmailAddressUnsafe email))
    pure (invitation, user)
  case mInvitation of
    Right (Just invitation) -> HostInvitation.hiStatus invitation `shouldBe` HostInvitation.Pending
    other -> expectationFailure $ "Expected the pending invitation, got " <> show other
  fmap isJust mUser `shouldBe` Right False

-- | Expect a successful claim. Return the effective_from of each validity row
-- of the new show's schedule.
expectEffectiveFrom :: TestDBConfig -> Either HandlerError OnboardResult -> IO [Day]
expectEffectiveFrom cfg result = case result of
  Left err -> expectationFailure ("Expected the claim to succeed, got " <> show err) >> pure []
  Right onboard -> bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Read $ do
      templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow (orShowId onboard))
      validities <- traverse (TRX.statement () . ShowSchedule.getValidityPeriodsForTemplate . ShowSchedule.stId) templates
      pure (map ShowSchedule.stvEffectiveFrom (concat validities))
    liftIO $ expectSetupRight dbResult

-- | Book an active show into a weekly slot that ends on this date.
bookShowUntil :: TestDBConfig -> DayOfWeek -> TimeOfDay -> TimeOfDay -> Day -> IO ()
bookShowUntil cfg day start end lastDay = bracketAppM cfg $ do
  dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
    showId <-
      unwrapInsert $
        Shows.insertShow
          Shows.Insert
            { Shows.siTitle = "Outgoing Show",
              Shows.siSlug = "outgoing-show",
              Shows.siDescription = Nothing,
              Shows.siLogoUrl = Nothing,
              Shows.siStatus = Shows.Active
            }
    templateId <-
      TRX.statement () $
        ShowSchedule.insertScheduleTemplate
          (ShowSchedule.ScheduleTemplateInsert showId day [1, 2, 3, 4, 5] start end "America/Los_Angeles" Nothing)
    _ <- unwrapInsert (ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) lastDay) (Just lastDay)))
    pure ()
  liftIO $ expectSetupRight dbResult
