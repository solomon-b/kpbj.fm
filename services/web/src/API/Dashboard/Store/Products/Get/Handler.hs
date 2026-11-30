{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Store.Products.Get.Handler (handler, action, ProductListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.Store.Products.Get.Templates (template)
import API.Links (apiLinks)
import API.Types (Routes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Products qualified as Products
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the products list page.
data ProductListViewData = ProductListViewData
  { plvUserMetadata :: UserMetadata.Model,
    plvProducts :: [Products.Model]
  }

-- | Business logic: fetch all products.
action ::
  UserMetadata.Model ->
  ExceptT HandlerError AppM ProductListViewData
action userMetadata = do
  -- Fetch all products
  products <- fromRightM throwDatabaseError $ execQuery Products.getAll

  pure
    ProductListViewData
      { plvUserMetadata = userMetadata,
        plvProducts = products
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Products list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata
    lift $
      renderDashboardPage
        hxRequest
        mFlash
        vd.plvUserMetadata
        NoShow
        NavStoreProducts
        (template vd.plvProducts)
