{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.EmailSends.Get.Handler (handler) where

--------------------------------------------------------------------------------

import API.Dashboard.EmailSends.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.EmailSends.Get.Templates.Page (Filters (..), filterForm, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardTemplate)
import App.Handler.Error (handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Number of sends per page.
pageSize :: Int64
pageSize = 50

-- | Handler for GET /dashboard/email-sends.
handler ::
  Satisfies 'Admin RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int64 ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) mLabelRaw mStatusRaw mSearchRaw mPage =
  handleHtmlErrors "Email sends list" apiLinks.rootGet $ do
    let filters =
          Filters
            { fLabel = normalizeText mLabelRaw,
              fStatus = mStatusRaw >>= EmailSends.parseStatus,
              fSearch = normalizeText mSearchRaw
            }
        page = max 1 (fromMaybe 1 mPage)
        offset = (page - 1) * pageSize
        isAppendRequest = hxRequest == IsHxRequest && page > 1

    sends <- fromRightM throwDatabaseError $ execQuery (EmailSends.getPage filters.fLabel filters.fStatus filters.fSearch pageSize offset)
    total <- fromRightM throwDatabaseError $ execQuery (EmailSends.countAll filters.fLabel filters.fStatus filters.fSearch)

    let hasMore = total > page * pageSize

    if isAppendRequest
      then pure $ renderItemsFragment sends page hasMore filters
      else do
        now <- liftIO getCurrentTime
        counts <- fromRightM throwDatabaseError $ execQuery (EmailSends.getCounts now)
        labels <- fromRightM throwDatabaseError $ execQuery EmailSends.getLabels
        lift $
          renderDashboardTemplate
            hxRequest
            mFlash
            auth.raMetadata
            NoShow
            NavEmailSends
            (Just (filterForm labels filters))
            Nothing
            (template counts filters sends page hasMore)

-- | Drop a filter value that is empty or only white space.
normalizeText :: Maybe Text -> Maybe Text
normalizeText = (>>= \text -> let stripped = Text.strip text in if Text.null stripped then Nothing else Just stripped)
