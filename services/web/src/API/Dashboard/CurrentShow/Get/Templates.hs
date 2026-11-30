module API.Dashboard.CurrentShow.Get.Templates (noShowsEmptyState) where

--------------------------------------------------------------------------------

import Component.Card qualified as Card
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Lucid qualified

--------------------------------------------------------------------------------

-- | Empty state when the user has no shows assigned.
noShowsEmptyState :: Lucid.Html ()
noShowsEmptyState =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] "No Shows Available"
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] "You don't have any shows assigned to your account yet."
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-1"]] "Contact an administrator to get started."
