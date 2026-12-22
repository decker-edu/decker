{-# LANGUAGE NoImplicitPrelude #-}

module Text.Decker.Server.Video where

import Control.Concurrent.STM (writeTChan)
import Control.Exception (onException)
import Control.Monad.State
import Data.ByteString qualified as BS
import Data.List qualified as List
import Data.Maybe
import Network.HTTP.Types
import Relude
import System.Directory
import System.FilePath.Posix
import System.IO (withBinaryFile)
import Network.Wai (getRequestBodyChunk)
import Text.Decker.Internal.Common
import Text.Decker.Internal.External (runExternal)
import Text.Decker.Server.Types
import Text.Regex.TDFA hiding (empty)
import Web.Scotty.Trans
import Text.Decker.Internal.Helper (safeRenameFile, uniqueTransientFileName)
import Text.Decker.Internal.MetaExtra (readDeckerMetaIO)

-- | Returns a JSON list of all existing WEBM video fragments for a recording
listRecordings :: AppActionM ()
listRecordings = do
  webm <- captureParam "1"
  webms <- liftIO $ existingVideos webm
  json webms

-- | Accepts the upload of a recording fragment. Either appends to existing
-- recordings or replaces them.
uploadRecording :: Bool -> AppActionM ()
uploadRecording append = do
  destination <- captureParam "1"
  chan <- reader channel
  exists <- liftIO $ doesDirectoryExist (takeDirectory destination)
  if exists && "-recording.webm" `List.isSuffixOf` destination
    then do
      tmp <- liftIO $ uniqueTransientFileName destination
      req <- request
      liftIO $ writeBody tmp (getRequestBodyChunk req)
      let operation = if append then Append tmp destination else Replace tmp destination
      atomically $ writeTChan chan (UploadComplete operation)
    else do
      text "ERROR: directory does not exist or file (suffix) is not uploadable"
      status status406

-- | Returns the video fragments of a recording in recording order: @webm@
-- itself (e.g. @foo-recording.webm@) and its numbered fragments
-- (@foo-recording-N.webm@). Recordings of other decks that merely share the
-- name prefix (@foo-bar-recording.webm@) are not included.
existingVideos :: FilePath -> IO [FilePath]
existingVideos webm = do
  let dir = takeDirectory webm
  exists <- doesDirectoryExist dir
  files <- if exists then listDirectory dir else return []
  return $ sortFragments [dir </> file | file <- files, isFragment file]
  where
    isFragment file =
      file == takeFileName webm
        || maybe False (\n -> file == takeFileName (setSequenceNumber n webm)) (getSequenceNumber file)

-- | Sorts video fragments by sequence number, numerically (@-2@ before @-10@).
-- A fragment without a number comes first.
sortFragments :: [FilePath] -> [FilePath]
sortFragments = sortOn (\file -> (getSequenceNumber file, file))

-- | Streams a request body into a file through a single handle. Pass WAI's
-- 'getRequestBodyChunk', not Scotty's 'bodyReader': the latter caches every
-- chunk in a list and becomes quadratic for large uploads. The partial file is
-- removed if the upload fails.
writeBody :: FilePath -> IO ByteString -> IO ()
writeBody path next =
  withBinaryFile path WriteMode loop `onException` removeFile path
  where
    loop h = do
      chunk <- next
      unless (BS.null chunk) $ BS.hPut h chunk >> loop h

-- | Converts a WEBM video file into an MP4 video file on the slow track. The audio is
-- transcoded to AAC.
transcodeVideoMp4 :: FilePath -> FilePath -> IO ()
transcodeVideoMp4 webm mp4 = do
  runFfmpeg webm mp4
  where
    runFfmpeg src dst = do
      meta <- readDeckerMetaIO deckerMetaFile
      tmp <- uniqueTransientFileName dst
      runExternal "tomp4-transcode" src tmp meta
      safeRenameFile tmp dst

-- Transcoding parameters
fast = ["-preset", "fast", "-vcodec", "copy"]

slow =
  [ "-pix_fmt",
    "yuv420p",
    "-crf",
    "27",
    "-preset",
    "slow",
    "-tune",
    "stillimage",
    "-ac",
    "1",
    "-movflags",
    "+faststart",
    "-vcodec",
    "libx264",
    "-af",
    "speechnorm",
    "-r",
    "30",
    "-metadata",
    "comment=decker-crunched"
  ]

concatVideoMp4' :: FilePath -> FilePath -> IO ()
concatVideoMp4' listFile mp4 = do
  runFfmpeg listFile mp4
  where
    runFfmpeg listFile dst = do
      meta <- readDeckerMetaIO deckerMetaFile
      tmp <- uniqueTransientFileName dst
      runExternal "tomp4-concat" listFile tmp meta
      safeRenameFile tmp dst

-- | Moves the upload into place and removes all other parts of previous
-- uploads. The upload is moved first, so that a failure never loses the new
-- recording. `decker crunch` makes the MP4. 'existingVideos' may spell the
-- path differently (@./foo-recording.webm@ for @foo-recording.webm@), so paths
-- are compared with 'equalFilePath'.
replaceVideoUpload :: FilePath -> FilePath -> IO ()
replaceVideoUpload upload webm = do
  webms <- existingVideos webm
  safeRenameFile upload webm
  mapM_ removeFile $ filter (not . equalFilePath webm) webms

-- | Appends the uploaded WEBM video to potentially already existing fragments.
-- `decker crunch` joins them into the MP4.
appendVideoUpload :: FilePath -> FilePath -> IO ()
appendVideoUpload upload webm = do
  existing <- existingVideos webm
  case existing of
    [] -> do
      replaceVideoUpload upload webm
    [single] -> do
      renameFile single (setSequenceNumber 0 webm)
      safeRenameFile upload (setSequenceNumber 1 webm)
    multiple -> do
      let number = getHighestSequenceNumber multiple
      safeRenameFile upload (setSequenceNumber (number + 1) webm)

-- | Sets the sequence number of a file. The number is appended to the base file
-- name just before the extension.
setSequenceNumber :: Int -> FilePath -> FilePath
setSequenceNumber n path =
  let pattern = "^(.*)-([0-9]+)(\\.[^.]+)$" :: String
      result = path =~ pattern :: (String, String, String, [String])
   in case result of
        (_, _, _, [name, _, ext]) -> name <> "-" <> show n <> ext
        (_, _, _, _) -> dropExtension path <> "-" <> show n <> takeExtension path

-- | Returns the sequence number of a file, if there is one.
getSequenceNumber :: FilePath -> Maybe Int
getSequenceNumber name =
  let pattern = "^.*-([0-9]+)\\.[^.]+$" :: String
      result = name =~ pattern :: (String, String, String, [String])
   in case result of
        (_, _, _, [num]) -> readMaybe num
        (_, _, _, _) -> Nothing

-- | Returns the highest sequence number of a list of files.
getHighestSequenceNumber :: [FilePath] -> Int
getHighestSequenceNumber files =
  let numbers = map getSequenceNumber files
   in foldl' max 0 (catMaybes numbers)
