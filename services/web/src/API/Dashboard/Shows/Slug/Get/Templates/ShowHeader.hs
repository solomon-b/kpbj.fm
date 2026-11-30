{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Get.Templates.ShowHeader
  ( renderShowHeader,
  )
where

--------------------------------------------------------------------------------

import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Control.Monad (forM_, unless)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Design (base, class_, desktop)
import Design.Tokens qualified as Tokens
import Domain.Types.Recurrence (formatRecurrence, recurrenceFromRow)
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Effects.Database.Tables.ShowHost qualified as ShowHost
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Markdown (renderContent)
import Lucid qualified
import OrphanInstances.TimeOfDay (formatScheduleDual)
import Rel8 (Result)

--------------------------------------------------------------------------------

-- | Render show header with info
renderShowHeader :: StorageBackend -> Shows.Model -> [ShowHost.ShowHostWithUser] -> [ShowSchedule.ScheduleTemplate Result] -> [ShowTags.Model] -> Lucid.Html ()
renderShowHeader backend showModel hosts schedules tags = do
  Card.section Card.Detail [Tokens.mb6] $ do
    Lucid.div_ [class_ $ do { base ["grid", "grid-cols-1", Tokens.gap6]; desktop ["grid-cols-4"] }] $ do
      -- Show Logo
      Lucid.div_ [class_ $ desktop ["col-span-1"]] $ do
        Lucid.div_ [class_ $ base [Tokens.fullWidth, "aspect-square", Tokens.bgAlt, Tokens.border2, Tokens.borderMuted, "flex", "items-center", "justify-center", Tokens.textSm, Tokens.fgMuted]] $ do
          case showModel.logoUrl of
            Just logoPath -> do
              let logoAlt = showModel.title <> " logo"
              Lucid.img_ [Lucid.src_ (buildMediaUrl backend logoPath), Lucid.alt_ logoAlt, class_ $ base [Tokens.fullWidth, "h-full", "object-cover"]]
            Nothing -> "No logo"

      -- Show Info
      Lucid.div_ [class_ $ desktop ["col-span-3"]] $ do
        Lucid.div_ [Lucid.class_ Tokens.mb4] $ do
          Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] $ Lucid.toHtml showModel.title

          Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb4]] $ do
            -- Show host information
            Lucid.span_ [Lucid.class_ Tokens.fontBold] "Host: "
            case hosts of
              [] -> ""
              (ShowHost.ShowHostWithUser {displayName = dn} : otherHosts) -> do
                Lucid.toHtml dn
                unless (null otherHosts) $ do
                  ", "
                  let otherNames = map (\(ShowHost.ShowHostWithUser {displayName = n}) -> Lucid.toHtml n) otherHosts
                  mconcat $ map (", " <>) otherNames
            " • "
            -- Show schedule information (sorted by start time, earliest first)
            Lucid.span_ [Lucid.class_ Tokens.fontBold] "Schedule: "
            case sortOn ShowSchedule.stStartTime schedules of
              [] -> ""
              sortedSchedules -> do
                let scheduleTexts = map renderSchedule sortedSchedules
                Lucid.toHtml $ Text.intercalate " • " scheduleTexts

        -- Show Description (only if present)
        forM_ showModel.description $ \description ->
          Lucid.div_ [Lucid.class_ Tokens.mb4] $ do
            Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "About The Show"
            renderContent description

        -- Tags. A tag is a badge and not a link, because the list of shows
        -- for a tag is a public page.
        unless (null tags) $
          Lucid.div_ [class_ $ base ["flex", "flex-wrap", Tokens.gap2]] $
            forM_ tags $ \tag ->
              Badge.badge Badge.Compact Badge.Neutral (Lucid.toHtml (ShowTags.stName tag))
  where
    renderSchedule :: ShowSchedule.ScheduleTemplate Result -> Text
    renderSchedule ShowSchedule.ScheduleTemplate {stDayOfWeek = dow, stWeeksOfMonth = weeks, stStartTime = st, stEndTime = et, stReplayStartTime = mReplay} =
      formatRecurrence (recurrenceFromRow dow weeks) <> " " <> formatScheduleDual st et mReplay
