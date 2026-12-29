{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.EmailSends.Get.Handler (handler) where

--------------------------------------------------------------------------------

import API.Dashboard.EmailSends.Get.Templates.Page (Filters (..), itemsFragment, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Page (pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Number of sends per page.
pageSize :: Limit
pageSize = 50

-- | Handler for GET /dashboard/email-sends.
handler ::
  Satisfies 'Admin RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe PageNumber ->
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
        (limit, offset) = pageWindow pageSize page

    rows <- fromRightM throwDatabaseError $ execQuery (EmailSends.getPage filters.fLabel filters.fStatus filters.fSearch (fromIntegral limit) (fromIntegral offset))

    let sends = paginate pageSize page rows

    if isAppendRequest hxRequest page
      then pure $ itemsFragment filters sends
      else do
        now <- liftIO getCurrentTime
        counts <- fromRightM throwDatabaseError $ execQuery (EmailSends.getCounts now)
        labels <- fromRightM throwDatabaseError $ execQuery EmailSends.getLabels
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            auth.raMetadata
            NoShow
            NavEmailSends
            (template counts labels filters sends)

-- | Drop a filter value that is empty or only white space.
normalizeText :: Maybe Text -> Maybe Text
normalizeText = (>>= \text -> let stripped = Text.strip text in if Text.null stripped then Nothing else Just stripped)
