{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.NewsletterSubscribers.Get.Handler (handler) where

--------------------------------------------------------------------------------

import API.Dashboard.NewsletterSubscribers.Get.Templates.Page (itemsFragment, template)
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
import Control.Monad.Trans (lift)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Page (pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Number of subscribers per page.
pageSize :: Limit
pageSize = 50

-- | Handler for GET /dashboard/newsletter-subscribers.
handler ::
  Satisfies 'Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  Maybe Text ->
  Maybe PageNumber ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) mSearchRaw mPage =
  handleHtmlErrors "Newsletter subscribers list" apiLinks.rootGet $ do
    let mSearch = normalizeSearch mSearchRaw
        page = max 1 (fromMaybe 1 mPage)
        (limit, offset) = pageWindow pageSize page

    rows <- fromRightM throwDatabaseError $ execQuery (NewsletterSubscribers.getPaginated mSearch (fromIntegral limit) (fromIntegral offset))

    let subscribers = paginate pageSize page rows

    if isAppendRequest hxRequest page
      then pure $ itemsFragment subscribers mSearch
      else do
        -- The full page shows the count of all subscribers for the search.
        total <- fromRightM throwDatabaseError $ execQuery (NewsletterSubscribers.countAll mSearch)
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            auth.raMetadata
            NoShow
            NavNewsletterSubscribers
            (template subscribers total mSearch)

-- | Drop empty/whitespace-only search strings.
normalizeSearch :: Maybe Text -> Maybe Text
normalizeSearch =
  (>>= \t -> let stripped = Text.strip t in if Text.null stripped then Nothing else Just stripped)
