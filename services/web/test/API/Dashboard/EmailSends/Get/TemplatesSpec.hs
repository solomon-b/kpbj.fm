module API.Dashboard.EmailSends.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.EmailSends.Get.Templates.Page (Filters (..), filterForm, renderRow, statusBadge, template)
import App.Dashboard.Page (Page (..), TopBar (..))
import Data.List (nub)
import Data.Text (Text)
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Types.Page qualified as Paginated
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.EmailSends.Get.Templates" $ do
  it "renders a failed row with its label, recipient, subject, status, and error" $ do
    let html = render (renderRow (row EmailSends.Failed (Just "ConnectionFailure: timed out")))
    mapM_
      (\needle -> html `shouldSatisfy` Lazy.isInfixOf needle)
      ["password-reset", "host@example.com", "Reset your password", "FAILED", "ConnectionFailure: timed out"]

  it "renders a sent row with no error line" $ do
    let html = render (renderRow (row EmailSends.Sent Nothing))
    html `shouldSatisfy` Lazy.isInfixOf "SENT"
    Lazy.count "<tr" html `shouldBe` 1

  it "escapes the subject" $ do
    let escaped = render (renderRow ((row EmailSends.Sent Nothing) {EmailSends.mSubject = "<b>hi</b>"}))
    escaped `shouldSatisfy` Lazy.isInfixOf "&lt;b&gt;hi&lt;/b&gt;"
    escaped `shouldNotSatisfy` Lazy.isInfixOf "<b>hi</b>"

  it "renders the time in Pacific time" $ do
    let finished = UTCTime (fromGregorian 2026 7 1) (3 * 3600 + 1800)
        html = render (renderRow ((row EmailSends.Sent Nothing) {EmailSends.mFinishedAt = finished}))
    html `shouldSatisfy` Lazy.isInfixOf "Jun 30"
    html `shouldSatisfy` Lazy.isInfixOf "20:30"

  it "puts the divider line under the error text" $ do
    let failed = render (renderRow (row EmailSends.Failed (Just "boom")))
        sent = render (renderRow (row EmailSends.Sent Nothing))
    Lazy.count "border-b" failed `shouldBe` 1
    Lazy.count "border-b" sent `shouldBe` 1

  it "renders the empty state with no counts block" $ do
    let html = renderBody (template [] [] (Filters Nothing Nothing Nothing) emptyPage)
    html `shouldSatisfy` Lazy.isInfixOf "No email sends yet."
    html `shouldNotSatisfy` Lazy.isInfixOf "email-counts-body"

  it "puts the filter form in the top bar, also for a search with no match" $ do
    let page = template [] ["verification"] (Filters Nothing Nothing (Just "nobody")) emptyPage
        leading = render page.pageTopBar.tbLeading
    leading `shouldSatisfy` Lazy.isInfixOf "name=\"search\""
    leading `shouldSatisfy` Lazy.isInfixOf "value=\"nobody\""
    leading `shouldSatisfy` Lazy.isInfixOf "verification"
    renderBody page `shouldNotSatisfy` Lazy.isInfixOf "name=\"search\""

  it "renders the search field with the current search text" $ do
    let html = render (filterForm [] (Filters Nothing Nothing (Just "ana@example.com")))
    html `shouldSatisfy` Lazy.isInfixOf "name=\"search\""
    html `shouldSatisfy` Lazy.isInfixOf "value=\"ana@example.com\""

  it "tells a search with no match apart from an empty table" $ do
    let html = renderBody (template [] [] (Filters Nothing Nothing (Just "nobody")) emptyPage)
    html `shouldSatisfy` Lazy.isInfixOf "No email sends match the filters."

  it "renders a count cell with a label on the 24 hour count and on the 7 day count" $ do
    let html = renderBody (template [EmailSends.CountRow "verification" EmailSends.Sent 12 80] [] (Filters Nothing Nothing Nothing) emptyPage)
    html `shouldSatisfy` Lazy.isInfixOf "verification"
    html `shouldSatisfy` Lazy.isInfixOf "24h: 12 · 7d: 80"
    html `shouldSatisfy` Lazy.isInfixOf "24h: 0 · 7d: 0"

  it "gives each status a different tone class" $ do
    let openingTags = map (Lazy.takeWhile (/= '>') . render . statusBadge) [minBound .. maxBound]
    length (nub openingTags) `shouldBe` 4

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | Render the body of a page.
renderBody :: Page -> Lazy.Text
renderBody page = render page.pageBody

-- | The first page of a list with no sends.
emptyPage :: Paginated.Page EmailSends.Model
emptyPage =
  Paginated.Page
    { Paginated.pageNumber = 1,
      Paginated.pageItems = [],
      Paginated.pageNext = Nothing
    }

row :: EmailSends.Status -> Maybe Text -> EmailSends.Model
row status mError =
  EmailSends.Model
    { EmailSends.mId = EmailSends.Id 1,
      EmailSends.mLabel = "password-reset",
      EmailSends.mRecipient = "host@example.com",
      EmailSends.mSubject = "Reset your password",
      EmailSends.mStatus = status,
      EmailSends.mError = mError,
      EmailSends.mFinishedAt = UTCTime (fromGregorian 2026 11 20) 3600
    }
