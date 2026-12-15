{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Episodes.New.Post.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.New.Post.Route (EpisodeUploadForm (..), TrackInfo (..))
import API.Links (dashboardEpisodesLinks, dashboardShowsLinks)
import API.Types
import Amazonka qualified as AWS
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Combinators (authorizeShow)
import App.Handler.Error (HandlerError, handleRedirectErrors, throwDatabaseError, throwNotFound, throwValidationError)
import App.Monad (AppM)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad (void)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Aeson qualified as Aeson
import Data.Has qualified as Has
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as T (null)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Text.Encoding qualified as Text
import Data.Time (Day, UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Domain.EpisodeLength (checkEpisodeFitsSlot)
import Domain.Types.FileStorage (BucketType (..), ResourceType (..))
import Domain.Types.FileUpload (uploadResultStoragePath)
import Domain.Types.Slug (Slug)
import Domain.Types.StorageBackend (StorageBackend)
import Domain.Types.Timezone (startOfPacificDay)
import Effects.Clock (currentSystemTime)
import Effects.ContentSanitization qualified as Sanitize
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTracks
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowHost qualified as ShowHost
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.StagedUploads qualified as StagedUploads
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.FileUpload qualified as FileUpload
import Effects.StagedUploads (ClaimError (..), claimAndRelocateUpload, claimErrorToText)
import Log qualified
import OrphanInstances.OneRow ()
import Rel8 (Result)
import Servant qualified
import Servant.Links qualified as Links
import Servant.Multipart (FileData, Mem)
import Text.Read (readMaybe)
import Utils (fromMaybeM, fromRightM, partitionEithers)

--------------------------------------------------------------------------------

handler ::
  Slug ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  EpisodeUploadForm ->
  AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
handler showSlug host@(Satisfies _ auth) form =
  handleRedirectErrors "Episode upload" (dashboardShowsLinks.episodeNewGet showSlug) $ do
    void $ authorizeShow host showSlug
    episodeId <- action auth.raUser auth.raMetadata showSlug form
    buildUploadRedirect showSlug episodeId

--------------------------------------------------------------------------------

-- | Business logic: fetch show, process upload.
--
-- Returns the created episode ID on success.
action ::
  User.Model ->
  UserMetadata.Model ->
  Slug ->
  EpisodeUploadForm ->
  ExceptT HandlerError AppM Episodes.Id
action user userMetadata showSlug form = do
  -- 1. Verify the show exists
  showModel <- fetchShowOrNotFound showSlug

  -- 2. Process the upload
  uploadResult <- lift $ processEpisodeUpload userMetadata user showModel form
  case uploadResult of
    Left err -> do
      Log.logInfo "Episode upload failed" err
      throwValidationError err
    Right episodeId -> do
      Log.logInfo ("Episode uploaded successfully: " <> display episodeId) ()
      pure episodeId

-- | Build redirect response after successful episode upload.
buildUploadRedirect ::
  Slug ->
  Episodes.Id ->
  ExceptT HandlerError AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
buildUploadRedirect showSlug episodeId = do
  fetchResult <- execQuery (Episodes.getEpisodeById episodeId)
  case fetchResult of
    Right (Just episode) -> do
      let detailLinkUri = Links.linkURI $ dashboardEpisodesLinks.detail showSlug episode.episodeNumber
          detailUrl = [i|/#{detailLinkUri}|] :: Text
          flash = FlashMessage Success "Episode Uploaded" "Your episode has been uploaded successfully."
      pure $ Servant.addHeader detailUrl $ Servant.addHeader (flashCookie (Just flash)) Servant.NoContent
    _ -> do
      Log.logInfo_ "Created episode but failed to retrieve it"
      let showListUri = Links.linkURI $ dashboardEpisodesLinks.list showSlug Nothing
          showListUrl = [i|/#{showListUri}|] :: Text
          flash = FlashMessage Warning "Episode Created" "Episode was created but there was an error loading details."
      pure $ Servant.addHeader showListUrl $ Servant.addHeader (flashCookie (Just flash)) Servant.NoContent

-- | Fetch show by slug or throw NotFound
fetchShowOrNotFound ::
  Slug ->
  ExceptT HandlerError AppM Shows.Model
fetchShowOrNotFound showSlug =
  fromMaybeM (throwNotFound "Show") $
    fromRightM throwDatabaseError $
      execQuery (Shows.getShowBySlug showSlug)

-- | Process episode upload form
processEpisodeUpload ::
  UserMetadata.Model ->
  User.Model ->
  Shows.Model ->
  EpisodeUploadForm ->
  AppM (Either Text Episodes.Id)
processEpisodeUpload _userMetadata user showModel form = do
  -- Get storage configuration from context
  backend <- asks (Has.getter @StorageBackend)
  mAwsEnv <- asks (Has.getter @(Maybe AWS.Env))

  -- Parse remaining form data
  case parseFormDataWithShow ((.id) showModel) showModel.slug form of
    Left validationError -> pure $ Left $ Sanitize.displayContentValidationError validationError
    Right episodeData -> do
      -- Verify user is host of the show (staff/admins can upload to any show)
      isAuthorized <-
        if UserMetadata.isStaffOrHigher _userMetadata.mUserRole
          then pure (Right True) -- Staff and Admins always authorized
          else execQuery (ShowHost.isUserHostOfShow (User.mId user) (Shows.Id episodeData.showId))

      -- The scheduled_date field holds a raw template_id and a raw date. Confirm
      -- that the show owns the slot and that the slot airs on the date. The air
      -- date is what the episode stores, so the answer is a yes or a no. This
      -- check runs before the upload, so a refused request writes no files.
      airsOnDate <- execQuery (ShowSchedule.templateAirsOn episodeData.scheduleTemplateId (Shows.Id episodeData.showId) episodeData.airDate)

      -- The slot's start and end times give the longest episode it can hold.
      templateResult <- execQuery (ShowSchedule.getScheduleTemplateById episodeData.scheduleTemplateId)

      case (isAuthorized, airsOnDate, templateResult) of
        (Left _err, _, _) -> pure $ Left "Database error checking host permissions"
        (_, Left _err, _) -> pure $ Left "Database error checking time slot"
        (_, _, Left _err) -> pure $ Left "Database error checking time slot"
        (Right isHost, Right airs, Right mTemplate)
          | not isHost -> pure $ Left "You are not authorized to create episodes for this show"
          | not airs -> rejectSlot episodeData
          | otherwise -> case mTemplate of
              -- 'templateAirsOn' found the template, so this branch needs a
              -- delete between the two reads.
              Nothing -> rejectSlot episodeData
              Just slotTemplate -> createEpisode backend mAwsEnv user slotTemplate episodeData form
  where
    rejectSlot episodeData = do
      Log.logAttention "Rejected episode upload: the template does not air on that date" (episodeData.showId, episodeData.scheduleTemplateId, episodeData.airDate)
      pure $ Left "That show does not air in that time slot on that date"

-- | Upload the files and insert the episode, its tracks, and its tags.
--
-- The caller has checked the host and the slot.
createEpisode ::
  StorageBackend ->
  Maybe AWS.Env ->
  User.Model ->
  -- | The slot the episode airs in
  ShowSchedule.ScheduleTemplate Result ->
  ParsedEpisodeData ->
  EpisodeUploadForm ->
  AppM (Either Text Episodes.Id)
createEpisode backend mAwsEnv user slotTemplate episodeData form = do
  -- Handle file uploads (pass the air date for file organization)
  -- Audio: Claimed from staged upload via token (uploaded via XHR before form submission)
  -- Artwork: Direct upload only (small files don't benefit from staged uploads)
  -- The storage path reads only the Pacific date back out of this
  -- instant, so the first instant of the air date gives the right path.
  uploadResults <- processFileUploads backend mAwsEnv (User.mId user) episodeData.showSlug slotTemplate (Just (startOfPacificDay episodeData.airDate)) (eufArtworkFile form) (eufAudioToken form)

  case uploadResults of
    Left uploadErr -> pure $ Left uploadErr
    Right (audioPath, mDurationSeconds, artworkPath) -> do
      -- Create episode insert
      let episodeInsert =
            Episodes.Insert
              { Episodes.eiId = Shows.Id episodeData.showId,
                Episodes.eiDescription = episodeData.description,
                Episodes.eiAudioFilePath = audioPath,
                Episodes.eiAudioFileSize = Nothing, -- TODO: Get from upload
                Episodes.eiAudioMimeType = Nothing, -- TODO: Get from upload
                Episodes.eiDurationSeconds = mDurationSeconds,
                Episodes.eiArtworkUrl = artworkPath,
                Episodes.eiScheduleTemplateId = Just episodeData.scheduleTemplateId,
                Episodes.eiAirDate = Just episodeData.airDate,
                Episodes.eiCreatedBy = User.mId user
              }

      -- Insert episode
      episodeResult <- execQuery (Episodes.insertEpisode episodeInsert)

      case episodeResult of
        Left err -> do
          Log.logInfo "Failed to insert episode" (Text.pack $ show err)
          pure $ Left "Failed to create episode"
        Right Nothing -> do
          Log.logInfo_ "Episode insert returned Nothing"
          pure $ Left "Failed to create episode"
        Right (Just episodeId) -> do
          -- Insert tracks if provided
          _ <- insertTracks episodeId episodeData.tracks
          -- Replace tags with provided ones (single atomic query)
          let tagNames = maybe [] parseTagList (eufTags form)
          _ <- execQuery (Episodes.replaceEpisodeTags episodeId tagNames)
          pure $ Right episodeId

-- | Parse form data into structured format with show info
parseFormDataWithShow :: Shows.Id -> Slug -> EpisodeUploadForm -> Either Sanitize.ContentValidationError ParsedEpisodeData
parseFormDataWithShow (Shows.Id showId) showSlug form = do
  -- Parse schedule value (format: "template_id|air_date")
  (scheduleTemplateId, airDate) <- case eufScheduledDate form of
    Nothing -> Left $ Sanitize.ContentInvalid "Scheduled date is required"
    Just "" -> Left $ Sanitize.ContentInvalid "Scheduled date is required"
    Just scheduleStr -> parseScheduleValue scheduleStr

  -- Sanitize and validate episode metadata
  let sanitizedDescription = Sanitize.sanitizeUserContent (eufDescription form)

  -- Validate content lengths
  validDescription <- Sanitize.validateContentLength 10000 sanitizedDescription

  -- Parse and sanitize tracks JSON
  tracks <- case eufTracksJson form of
    Nothing -> Right []
    Just tracksJson -> case Aeson.eitherDecodeStrict (Text.encodeUtf8 tracksJson) of
      Left err -> Left $ Sanitize.ContentInvalid $ "Invalid tracks JSON: " <> Text.pack err
      Right trackList -> Right $ sanitizeTrackList trackList

  Right $
    ParsedEpisodeData
      { showId = showId,
        showSlug = showSlug,
        description = Just validDescription,
        scheduleTemplateId = scheduleTemplateId,
        airDate = airDate,
        tracks = tracks
      }

-- | Parse the schedule value from the form (format: "template_id|air_date").
--
-- The value gives a slot and a date. It does not give a time.
-- 'ShowSchedule.templateAirTimeOn' reads the air time from the template. The
-- client therefore cannot set an air time that differs from the template.
parseScheduleValue :: Text -> Either Sanitize.ContentValidationError (ShowSchedule.TemplateId, Day)
parseScheduleValue txt =
  case Text.splitOn "|" txt of
    [tidStr, dateStr] -> do
      tid <- case readMaybe (Text.unpack tidStr) of
        Just n -> Right $ ShowSchedule.TemplateId n
        Nothing -> Left $ Sanitize.ContentInvalid $ "Invalid template ID: " <> tidStr
      airDate <- case parseTimeM True defaultTimeLocale "%Y-%m-%d" (Text.unpack dateStr) of
        Just d -> Right d
        Nothing -> Left $ Sanitize.ContentInvalid $ "Invalid air date: " <> dateStr
      Right (tid, airDate)
    _ -> Left $ Sanitize.ContentInvalid $ "Invalid schedule format: " <> txt

-- | Sanitize track list by sanitizing all text fields
sanitizeTrackList :: [TrackInfo] -> [TrackInfo]
sanitizeTrackList = map sanitizeTrack
  where
    sanitizeTrack track =
      TrackInfo
        { tiTitle = Sanitize.sanitizePlainText (tiTitle track),
          tiArtist = Sanitize.sanitizePlainText (tiArtist track)
        }

data ParsedEpisodeData = ParsedEpisodeData
  { showId :: Int64,
    showSlug :: Slug,
    description :: Maybe Text,
    scheduleTemplateId :: ShowSchedule.TemplateId,
    airDate :: Day,
    tracks :: [TrackInfo]
  }
  deriving stock (Show, Eq)

-- | Process file uploads (audio and artwork)
--
-- Audio uses staged uploads - file is uploaded via XHR before form submission,
-- and we receive a token to claim the upload. The file is then moved from
-- the staging area to its final location based on the air date.
--
-- Artwork uses direct form submission (small files don't benefit from staged uploads).
--
-- Audio is always required for episode creation. The upload handler measured
-- the audio length and stored it on the staged row. This function reads the
-- row before the claim, because the claim moves the file and spends the token.
-- Audio too long for the slot is refused before the claim, so the staged row
-- stays pending and the host can upload a shorter file.
processFileUploads ::
  -- | Storage backend
  StorageBackend ->
  -- | AWS environment (for S3)
  Maybe AWS.Env ->
  -- | User ID (for claiming staged uploads)
  User.Id ->
  -- | Show slug (for file organization)
  Slug ->
  -- | The slot the episode airs in
  ShowSchedule.ScheduleTemplate Result ->
  -- | Scheduled date (air date for file organization)
  Maybe UTCTime ->
  -- | Artwork file (direct upload)
  Maybe (FileData Mem) ->
  -- | Audio token (staged upload)
  Maybe Text ->
  -- | (audioPath, audio length in seconds, artworkPath)
  AppM (Either Text (Maybe Text, Maybe Int64, Maybe Text))
processFileUploads backend mAwsEnv userId showSlug slotTemplate mScheduledDate mArtworkFile mAudioToken = do
  -- Get the air date for file organization (use current time as fallback).
  -- NOTE: File paths are set at upload time and never relocated on reschedule.
  -- If downloads are added later, generate user-facing filenames from episode
  -- metadata (air date, slug, etc.) rather than relying on storage paths.
  airDate <- maybe currentSystemTime pure mScheduledDate

  -- Process main audio file (always required)
  -- Audio is uploaded via staged upload, then moved to final location with air date
  audioResult <- case mAudioToken of
    Just token | not (T.null token) -> do
      stagedResult <- execQuery (StagedUploads.getByToken (StagedUploads.Token token))
      case stagedResult of
        Left err -> do
          Log.logAttention "Failed to read staged audio upload" (Text.pack $ show err)
          pure $ Left "Failed to read uploaded file"
        Right Nothing -> do
          Log.logInfo "Staged audio upload not found" token
          pure $ Left $ claimErrorToText ClaimNotFound
        Right (Just stagedUpload) ->
          case stagedAudioFitsSlot slotTemplate stagedUpload of
            Left lengthErr -> do
              Log.logInfo "Rejected episode audio: wrong length for its slot" (StagedUploads.durationSeconds stagedUpload)
              pure $ Left lengthErr
            Right () -> do
              -- Claim and relocate to audio/{air_date}/episodes/{show-slug}-{random}.ext
              result <-
                claimAndRelocateUpload
                  userId
                  token
                  StagedUploads.EpisodeAudio
                  AudioBucket
                  EpisodeAudio
                  airDate
                  (display showSlug)
              pure $ case result of
                Left err -> Left err
                Right path -> Right (Just path, StagedUploads.durationSeconds stagedUpload)
    _ -> pure $ Left "Audio file is required"

  -- Process artwork file (optional, direct upload only)
  artworkResult <- case mArtworkFile of
    Nothing -> pure $ Right Nothing
    Just artworkFile -> do
      result <- FileUpload.uploadEpisodeArtwork backend mAwsEnv showSlug mScheduledDate artworkFile
      case result of
        Left err -> do
          Log.logInfo "Failed to upload artwork file" (Text.pack $ show err)
          pure $ Left $ Text.pack $ show err -- Invalid file provided, reject entire operation
        Right Nothing -> pure $ Right Nothing -- No file selected
        Right (Just uploadResult) ->
          pure $ Right $ Just $ Text.pack $ uploadResultStoragePath uploadResult

  case (audioResult, artworkResult) of
    (Left audioErr, _) -> pure $ Left audioErr
    (Right (audioPath, mDurationSeconds), Left _artworkErr) -> pure $ Right (audioPath, mDurationSeconds, Nothing)
    (Right (audioPath, mDurationSeconds), Right artworkPath) -> pure $ Right (audioPath, mDurationSeconds, artworkPath)

-- | Check that staged audio ends before the station break of its slot, and
-- no more than one minute before it.
--
-- A staged row with no length fails. The database refuses an episode that
-- has audio and no length.
stagedAudioFitsSlot ::
  ShowSchedule.ScheduleTemplate Result ->
  StagedUploads.Model ->
  Either Text ()
stagedAudioFitsSlot slotTemplate stagedUpload =
  case StagedUploads.durationSeconds stagedUpload of
    Nothing -> Left "Could not read the audio length. Upload the file again."
    Just audioSeconds ->
      checkEpisodeFitsSlot slotTemplate.stStartTime slotTemplate.stEndTime audioSeconds

-- | Insert track listings for episode
insertTracks ::
  Episodes.Id ->
  [TrackInfo] ->
  AppM (Either Text [EpisodeTracks.Id])
insertTracks episodeId tracks = do
  results <- mapM (insertTrack episodeId) (zip [1 ..] tracks)
  let (errors, trackIds) = partitionEithers results

  if null errors
    then pure $ Right trackIds
    else do
      Log.logInfo "Some tracks failed to insert" errors
      pure $ Left "Failed to insert some tracks"
  where
    insertTrack ::
      Episodes.Id ->
      (Int64, TrackInfo) ->
      AppM (Either Text EpisodeTracks.Id)
    insertTrack epId (trackNum, track) = do
      let trackInsert =
            EpisodeTracks.Insert
              { EpisodeTracks.etiEpisodeId = epId,
                EpisodeTracks.etiTrackNumber = trackNum,
                EpisodeTracks.etiTitle = tiTitle track,
                EpisodeTracks.etiArtist = tiArtist track
              }

      result <- execQuery (EpisodeTracks.insertEpisodeTrack trackInsert)
      case result of
        Left err -> pure $ Left $ "Failed to insert track: " <> Text.pack (show err)
        Right (Just trackId) -> pure $ Right trackId
        Right Nothing -> pure $ Left "Track insert returned Nothing"

--------------------------------------------------------------------------------
-- Tag Processing

-- | Parse comma-separated tag list into individual tag names.
parseTagList :: Text -> [Text]
parseTagList = filter (not . Text.null) . map Text.strip . Text.splitOn ","
