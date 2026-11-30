{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.NewsletterSubscribers.Get.Handler (handler) where

--------------------------------------------------------------------------------

import API.Dashboard.NewsletterSubscribers.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.NewsletterSubscribers.Get.Templates.Page (template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Number of subscribers per page.
pageSize :: Int64
pageSize = 50

-- | Handler for GET /dashboard/newsletter-subscribers.
handler ::
  Satisfies 'Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  Maybe Text ->
  Maybe Int64 ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) mSearchRaw mPage =
  handleHtmlErrors "Newsletter subscribers list" apiLinks.rootGet $ do
    let mSearch = normalizeSearch mSearchRaw
        page = max 1 (fromMaybe 1 mPage)
        offset = (page - 1) * pageSize
        isAppendRequest = hxRequest == IsHxRequest && page > 1

    subscribers <- fromRightM throwDatabaseError $ execQuery (NewsletterSubscribers.getPaginated mSearch pageSize offset)
    total <- fromRightM throwDatabaseError $ execQuery (NewsletterSubscribers.countAll mSearch)

    let hasMore = total > page * pageSize

    if isAppendRequest
      then pure $ renderItemsFragment subscribers page hasMore mSearch
      else
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            auth.raMetadata
            NoShow
            NavNewsletterSubscribers
            (template subscribers total page hasMore mSearch)

-- | Drop empty/whitespace-only search strings.
normalizeSearch :: Maybe Text -> Maybe Text
normalizeSearch =
  (>>= \t -> let stripped = Text.strip t in if Text.null stripped then Nothing else Just stripped)
