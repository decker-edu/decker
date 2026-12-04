{-# LANGUAGE NoImplicitPrelude #-}

module Text.Decker.Internal.MetaExtra where

import Control.Monad (foldM)
import Data.Aeson.Encode.Pretty qualified as A
import Data.List qualified as List
import Development.Shake (Action, need, putVerbose)
import Relude
import System.Directory qualified as Dir
import System.FilePath (takeDirectory, (</>))
import Text.Decker.Internal.Common (metaArgsFile, publicDir)
import Text.Decker.Internal.Helper (makeRelativeTo)
import Text.Decker.Internal.Meta (FromMetaValue (..), addMetaValue, adjustMetaStringsBelowM, fromPandocMeta, getMetaValue, lookupMetaOrElse, mergePandocMeta, overrideMeta, readMetaDataFile)
import Text.Decker.Internal.URI (makeProjectPath)
import Text.Decker.Resource.Template (readTemplateMeta, readTemplateMetaIO)
import Text.Pandoc (Pandoc (..))
import Text.Pandoc.Definition (Meta (..), MetaValue (..), nullMeta)
import Text.Pandoc.Shared (addMetaField)
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time (getCurrentTime)

embedMetaMeta :: Pandoc -> Pandoc
embedMetaMeta (Pandoc meta blocks) = Pandoc metaMeta blocks
  where
    metaMeta = addMetaField "decker-meta" (decodeUtf8 $ A.encodePretty $ fromPandocMeta meta :: Text) meta

-- | Check for additional meta files specified in the Meta option `meta-data`.
-- Assumes that files are specified with absolute paths.
readAdditionalMeta :: Meta -> FilePath -> Meta -> Action Meta
readAdditionalMeta globalMeta base meta = do
  let metaFiles = lookupMetaOrElse [] "meta-data" meta :: [String]
  putVerbose $ "# --> readAdditionalMeta: " <> show metaFiles
  moreMeta <- traverse (readMetaData globalMeta) metaFiles
  return $ foldr mergePandocMeta meta (reverse moreMeta)

-- | Reads a meta data file. All values that are paths to local project files
-- are made absolute. Files referenced in `meta-data` are recursively loaded
-- and merged.
readMetaData :: Meta -> FilePath -> Action Meta
readMetaData globalMeta path = do
  need [path]
  putVerbose $ "# --> readMetaData: " <> path
  let base = takeDirectory path
  meta <- liftIO $ fromRight nullMeta <$> readMetaDataFile path
  adjustMetaPaths globalMeta base meta >>= readAdditionalMeta globalMeta base

readDeckerMeta :: FilePath -> Action Meta
readDeckerMeta file = do
  deckerMeta <- readMetaData nullMeta file
  args <- liftIO metaArgsFile
  argsMeta <- readMetaData nullMeta args
  let baseMeta = mergePandocMeta argsMeta deckerMeta
  defaultMeta <- readTemplateMeta baseMeta
  let merged = applyGlobalLectureMode argsMeta $ mergePandocMeta baseMeta defaultMeta
  time <- liftIO $ formatTime defaultTimeLocale "%d.%m.%Y %H:%M" <$> getCurrentTime
  return $ addMetaValue "build-time" time merged

readMetaDataIO :: Meta -> FilePath -> IO Meta
readMetaDataIO globalMeta path = do
  -- putStrLn $ "# --> readMetaDataIO: " <> path
  let base = takeDirectory path
  meta <- liftIO $ fromRight nullMeta <$> readMetaDataFile path
  adjustMetaPaths globalMeta base meta >>= readAdditionalMetaIO globalMeta base

readAdditionalMetaIO :: Meta -> FilePath -> Meta -> IO Meta
readAdditionalMetaIO globalMeta base meta = do
  let metaFiles = lookupMetaOrElse [] "meta-data" meta :: [String]
  -- putStrLn $ "# --> readAdditionalMeta: " <> show metaFiles
  moreMeta <- traverse (readMetaDataIO globalMeta) metaFiles
  return $ foldr mergePandocMeta meta (reverse moreMeta)

readDeckerMetaIO :: FilePath -> IO Meta
readDeckerMetaIO file = do
  deckerMeta <- readMetaDataIO nullMeta file
  args <- metaArgsFile
  argsMeta <- readMetaDataIO nullMeta args
  let baseMeta = mergePandocMeta argsMeta deckerMeta
  defaultMeta <- readTemplateMetaIO baseMeta
  return $ applyGlobalLectureMode argsMeta $ mergePandocMeta baseMeta defaultMeta

-- | Key of the meta data that overrides other meta values with @-l@.
lectureModeKey :: Text
lectureModeKey = "publish.lecture-mode"

-- | Is lecture publishing (@-l@) enabled? @-l@ sets @lecture.publish@ to
-- @true@. The strings @yes@ and @true@ (from @-m lecture.publish=yes@) count
-- as well.
isLectureMode :: Meta -> Bool
isLectureMode meta =
  case getMetaValue "lecture.publish" meta of
    Just (MetaBool flag) -> flag
    Just value -> (fromMetaValue value :: Maybe Text) `elem` [Just "yes", Just "true"]
    Nothing -> False

-- | With @-l@ (looked up in @flags@), overrides values in @meta@ with those
-- below @publish.lecture-mode@ in @meta@. Lists are replaced, not merged.
applyLectureMode :: Meta -> Meta -> Meta
applyLectureMode flags meta
  | isLectureMode flags,
    Just (MetaMap patch) <- getMetaValue lectureModeKey meta =
      overrideMeta (Meta patch) meta
  | otherwise = meta

-- | Applies the lecture mode overrides to the merged global meta data. Values
-- from the command line (@-m@) are applied again on top, so they still win.
applyGlobalLectureMode :: Meta -> Meta -> Meta
applyGlobalLectureMode argsMeta merged
  | isLectureMode argsMeta = overrideMeta argsMeta (applyLectureMode argsMeta merged)
  | otherwise = merged

-- | Reads additional meta data from files listed in `meta-data:`. In case of
-- conflict, order of encounter determines preference. Later values win. With
-- @-l@, the document's own @publish.lecture-mode@ overrides are applied last.
expandMeta :: Meta -> FilePath -> Pandoc -> Action Pandoc
expandMeta globalMeta base (Pandoc docMeta content) = do
  expanded <-
    adjustMetaPaths globalMeta base docMeta
      >>= readAdditionalMeta globalMeta base
  return (Pandoc (applyLectureMode globalMeta expanded) content)

-- | Adjusts meta data values that reference local files needed at run-time (by
-- some plugin, presumeably) and at compile-time (by some template). Lists of
-- these variables can be specified in the meta data.
adjustMetaPaths :: (MonadFail m, MonadIO m) => Meta -> FilePath -> Meta -> m Meta
adjustMetaPaths globalMeta base meta = do
  let variables = pathVariables (mergePandocMeta meta globalMeta)
  -- Path values below `publish.lecture-mode` are relative to this file, too.
  let overrides =
        case getMetaValue lectureModeKey meta of
          Just (MetaMap _) -> map (\v -> lectureModeKey <> "." <> v) variables
          _ -> []
  adjustMetaVariables (adjust base) (variables <> overrides) meta
  where
    adjust base path = do
      let apath = makeProjectPath base (toString path)
      isDir <- liftIO $ Dir.doesDirectoryExist apath
      isFile <- liftIO $ Dir.doesFileExist apath
      if isFile || isDir
        then do
          return $ toText apath
        else do
          return path

-- | Adjusts meta data values that reference files needed at run-time (by some
-- plugin, presumeably) and at compile-time (by some template). Lists of these
-- variables can be specified in the meta data.
needMetaTargets :: FilePath -> Meta -> Action Meta
needMetaTargets base meta =
  adjustMetaVariables (adjustR base) (runtimePathVariables meta) meta
    >>= adjustMetaVariables (adjustC base) (compiletimePathVariables meta)
  where
    adjustR base path = do
      let stringPath = toString path
      isFile <- liftIO $ Dir.doesFileExist stringPath
      if isFile
        then do
          need [publicDir </> stringPath]
          let relativePath = makeRelativeTo base stringPath
          return $ toText relativePath
        else do
          return path
    adjustC base path = do
      let pathString = toString path
      isDir <- liftIO $ Dir.doesDirectoryExist pathString
      unless isDir (need [pathString])
      return path

adjustMetaVariables :: (MonadFail m, MonadIO m) => (Text -> m Text) -> [Text] -> Meta -> m Meta
adjustMetaVariables action keys meta = foldM func meta keys
  where
    func meta key = adjustMetaStringsBelowM action key meta

-- | Merges global meta data into the document. Document meta values have
-- preference.
mergeDocumentMeta :: (Monad m) => Meta -> Pandoc -> m Pandoc
mergeDocumentMeta globalMeta (Pandoc docMeta content) = do
  let combinedMeta = mergePandocMeta docMeta globalMeta
  return (Pandoc combinedMeta content)

pathVariables :: Meta -> [Text]
pathVariables meta =
  List.nub $ compiletimePathVariables meta <> runtimePathVariables meta

-- TODO: what does this even mean?
compiletimePathVariables :: Meta -> [Text]
compiletimePathVariables meta =
  List.nub
    $ [ "csl",
        "bibliography",
        "meta-data",
        "static-resource-dirs",
        "static-resources",
        "extra-highlight-syntax"
      ]
    <> lookupMetaOrElse [] "compiletime-path-variables" meta

-- TODO: what does this even mean?
runtimePathVariables :: Meta -> [Text]
runtimePathVariables meta =
  List.nub $ ["template"] <> lookupMetaOrElse [] "runtime-path-variables" meta
