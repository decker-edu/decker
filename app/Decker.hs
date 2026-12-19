module Decker where

import Control.Concurrent
import Control.Exception (SomeException (SomeException), catch)
import Control.Lens ((^.))
import Control.Lens qualified as Control.Lens.Getter
import Control.Monad.Extra
import Data.Aeson (encodeFile)
import Control.Applicative ((<|>))
import Data.Either (partitionEithers, rights)
import Data.IORef ()
import Data.List
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.String ()
import Data.Time.Format.ISO8601
import Development.Shake
import GHC.IO.Encoding
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Directory qualified as Dir
import System.Directory.Extra (getFileSize)
import System.FilePath.Glob qualified as Glob

-- import System.FilePath.Posix

import Path (parseRelDir)
import Path.IO (copyDirRecur)
import System.Directory (makeRelativeToCurrentDirectory)
import System.FilePath
import System.IO
import Text.Decker.Exam.Exam
import Text.Decker.Exam.Question
import Text.Decker.Exam.Render
import Text.Decker.Exam.Xml
import Text.Decker.Filter.Index
import Text.Decker.Internal.Caches
import Text.Decker.Internal.Common
import Text.Decker.Internal.Diagnostics (reportFor, withDiagnostics)
import Text.Decker.Internal.External (
    runExternal,
    runExternalForSVG,
 )
import Text.Decker.Internal.Helper
import Text.Decker.Internal.Meta
import Text.Decker.Internal.PdfBrowser (chromeHost, withHeadlessChrome, withPdfServer)
import Text.Decker.Internal.PdfExport
import Text.Decker.Project.ActionContext (Flags (LectureFlag, PortFlag, ProjectDirFlag), actionContext, extra)
import Text.Decker.Project.Glob (fastGlobFiles')
import Text.Decker.Project.Project
import Text.Decker.Project.Shake
import Text.Decker.Project.Version
import Text.Decker.Chatty.Upload (syncChattyToStore)
import Text.Decker.Reader.Markdown (generateChattyMarkdown)
import Text.Decker.Resource.Resource
import Text.Decker.Resource.Zip
import Text.Decker.Server.Server (aPort)
import Text.Decker.Writer.Layout
import Text.Groom
import Text.Pandoc (Meta)
import System.Console.GetOpt qualified as GetOpt
import System.Environment (getArgs)

main :: IO ()
main = do
  setLocaleEncoding utf8
  -- Honor --project-dir/-d before locating the project root. When given, the
  -- directory is used verbatim and pins the project root (no upward search).
  -- The flag is also parsed (and ignored) by the Shake rules later, so it need
  -- not be stripped from the arguments.
  args <- getArgs
  let flags = rights $ (\(r, _, _) -> r) $ GetOpt.getOpt GetOpt.Permute deckerFlags args
  setProjectDirectory $ listToMaybe [dir | ProjectDirFlag dir <- flags]
  run

needTargets sel = needTargets' [sel]

-- | When a vector store is configured (`chatty.vector-store-id` is set), clean
-- the chatty/ directory, (re)generate the annotated markdown for exactly the
-- given source documents (decks and pages, with their includes), and sync it to
-- the OpenAI vector store. The store ends up mirroring precisely the set of
-- documents that were published, so draft/excluded sources are removed from it
-- as well. Does nothing when no store is configured.
syncChattyVectorStore :: Meta -> [FilePath] -> Action ()
syncChattyVectorStore meta sources = do
  let storeId = lookupMetaOrElse "" "chatty.vector-store-id" meta :: String
  unless (null storeId) $ do
    putNormal "# syncing annotated chatty markdown to vector store"
    liftIO $ tryRemoveDirectory "chatty"
    sources' <- withIndexSource sources
    generateChattyMarkdown meta sources'
    liftIO syncChattyToStore

-- | Append the project index source ('indexSource', i.e. @index.md@) to the
-- given list of chatty sources when it exists. The index is neither a deck nor
-- a page, so it is not part of the regular target lists, but it should still be
-- mirrored into the vector store.
withIndexSource :: [FilePath] -> Action [FilePath]
withIndexSource sources = do
  exists <- doesFileExist indexSource
  return $ if exists then sources <> [indexSource] else sources

needTargets' :: [Control.Lens.Getter.Getting Dependencies Targets Dependencies] -> Targets -> Action ()
needTargets' sels targets = do
  let ts = concatMap (\s -> Map.keys (targets ^. s)) sels
  need ts

needPublicIfExists :: FilePath -> Action ()
needPublicIfExists source = do
  let target = publicDir </> source
  exists <- doesFileExist source
  if exists
    then do
      need [target]
    else do
      removeFileA target

needPublicIfExistsGlob :: FilePath -> Action ()
needPublicIfExistsGlob source = do
  files <- liftIO $ Glob.glob source
  relative <- liftIO $ mapM makeRelativeToCurrentDirectory files
  forM_ relative needPublicIfExists

-- | Remove a file, but don't worry if it fails
removeFileA :: FilePath -> Action ()
removeFileA target = do
  didIt <- liftIO $ (removeFile target >> return True) `catch` \(SomeException e) -> return False
  when didIt $ putNormal $ "# rm (for " <> target <> ")"

serverPort = 8888

serverUrl port = "http://localhost:" ++ show port

generatedIndex = publicDir </> "index-generated.html"

indexFile = publicDir </> "index.html"

run :: IO ()
run = do
  runDecker (deckerRules)

--

runArgs :: [String] -> IO ()
runArgs args = do
  runDeckerArgs args (deckerRules)

deckerRules = do
  (getGlobalMeta, getDeps, getTemplate) <- prepCaches
  addTargetInfoOracles getGlobalMeta
  getQuestionSources <- addQuestionSourcesOracle getDeps
  transient <- liftIO transientDir
  devRun <- liftIO isDevelopmentRun

  -- Only one PDF export at a time. Chrome freezes on concurrent exports.
  chromeResource <- newResource "Chrome" 1
  -- Exports the HTML file src in public/ to the PDF file out with export.
  let pdfFromHtml export src out = do
        context <- actionContext
        meta <- getGlobalMeta
        withResource chromeResource 1 $ do
          putInfo $ "# chrome started ... (for " <> out <> ")"
          -- Chrome loads the document from the server. Both run only while
          -- the document is exported, unless a server is running already.
          liftIO
            $ withPdfServer context
            $ \port -> withHeadlessChrome meta
            $ export ("http://" <> chromeHost <> ":" <> show port </> makeRelative publicDir src) out chromeHost
          putInfo $ "# chrome finished (for " <> out <> ")"

  want ["html"]
  addHelpSuffix "Commands:"
  addHelpSuffix "  - clean - Remove all generated files."
  addHelpSuffix "  - purge - Your sins will be forgiven."
  addHelpSuffix "  - example - Create an example project."
  addHelpSuffix "  - serve - Start just the server."
  addHelpSuffix "  - crunch - Compress all recordings to smaller size. Takes a while and will drain your battery."
  addHelpSuffix "  - transcribe - Transcribe recorded videos. Takes a while and will drain your battery."
  addHelpSuffix "  - pdf - Build PDF versions of all decks (*-deck.md)."
  addHelpSuffix "  - version - Print version information"
  addHelpSuffix "  - check - Check the existence of usefull external programs"
  addHelpSuffix "  - format - Format Decker Markdown from stdin to stdout. Use with your favourite text editor."
  addHelpSuffix "  - chatty - Build and sync chatty markdown files to an OpenAI vector store."
  addHelpSuffix "  - exam-builder - Browse exam questions and compose *-exam.yaml collections in a web app."
  addHelpSuffix "  - agent-guide [TOPIC] - Print the guide for AI agents that author Decker content (--all: every topic)."
  addHelpSuffix "  - agent-docs - Write the Claude skill (.claude/skills/decker/SKILL.md) and an AGENTS.md section that point agents to `decker agent-guide`."
  addHelpSuffix "  - info --json - Print project facts (targets, configuration, fragment templates) as JSON."
  addHelpSuffix ""
  addHelpSuffix "For additional information see: https://decker-edu.github.io/decker/users-guide/decker-users-guide.html"
  --
  withTargetDocs "Build HTML previews of all questions (*-quest.yaml)." $
    phony "questions" $ do
      need ["support"]
      getDeps >>= needTargets questions
  --
  withTargetDocs "Build HTML versions of all decks and pages (*-deck.md, *-page.md)." $
    phony "html" $ do
      need ["support", "questions"]
      getDeps >>= needTargets' [decks, pages]
  --
  withTargetDocs "Build HTML versions of all decks (*-deck.md)." $
    phony "decks" $ do
      meta <- getGlobalMeta
      need ["support"]
      getDeps >>= needTargets decks
  --
  withTargetDocs "Build HTML versions of all handouts (from *-deck.md)." $
    phony "handouts" $ do
      need ["support", "questions"]
      getDeps >>= needTargets' [handouts]
  --
  withTargetDocs "Build HTML versions of all pages (*-page.md)." $
    phony "pages" $ do
      need ["support", "questions"]
      getDeps >>= needTargets' [pages]
  --
  --
  withTargetDocs "Compile global search index." $
    phony "search-index" $ do
      putInfo "# compiling search index ..."
      meta <- getGlobalMeta
      deps <- getDeps
      let deckSrcs = Map.elems $ deps ^. decks
      _ <- buildIndex (publicDir </> "index.json") meta deckSrcs
      return ()

  --
  withTargetDocs "If a tree falls in a forest and no one is there to hear, does it make a sound?" $
    phony "observed" $ do
      watchChangesAndRepeat
      need ["support"]
      pages <- currentlyServedPages
      need $ map (publicDir </>) pages
  --
  unless devRun $ do
    priority 5 $ do
      (supportDir </> deckerGitCommitId) %> \out -> do
        meta <- getGlobalMeta
        liftIO $ do
          createDirectoryIfMissing True supportDir
          touchFile out
          (Resources dr pr) <- deckerResources meta
          extractFast dr
          extractFast pr

  priority 4 $ do
    publicDir <//> "*-deck.html" %> \out -> do
      targets <- getDeps
      let src = lookupSource decks out targets
      need [src]
      meta <- addMetaKeyValue "targets" targets <$> getGlobalMeta
      markdownToHtml htmlDeck meta getTemplate src out
      needPublicIfExists $ replaceSuffix "-deck.md" "-annot.json" src
      needPublicIfExists $ replaceSuffix "-deck.md" "-manip.json" src
      needPublicIfExists $ replaceSuffix "-deck.md" "-times.json" src
      needPublicIfExists $ replaceSuffix "-deck.md" "-transcript.json" src
      needPublicIfExists $ replaceSuffix "-deck.md" "-recording.mp4" src
      needPublicIfExists $ replaceSuffix "-deck.md" "-recording.vtt" src
      needPublicIfExistsGlob $ replaceSuffix "-deck.md" "-recording-*.vtt" src
    --
    publicDir <//> "*-deck.pdf" %> \out ->
      do
        let src = replaceSuffix "-deck.pdf" "-deck.html" out
        let annot = replaceSuffix "-deck.pdf" "-annot.json" $ makeRelative publicDir out
        -- This is the right way to depend on an optional file. Just check for the
        -- files existence with the Shake function `doesFileExist`.
        exists <- doesFileExist annot
        when exists $ need [annot]
        -- support is phony and would rebuild the PDF every time: order only.
        orderOnly ["support"]
        need [src]
        pdfFromHtml exportPdf src out
    --
    publicDir <//> "*-page.pdf" %> \out -> do
      let src = replaceSuffix "-page.pdf" "-page.html" out
      orderOnly ["support"]
      need [src]
      pdfFromHtml exportPagePdf src out

    {- publicDir <//> "*-deck.pdf" %> \out -> do
        let src = replaceSuffix "-deck.pdf" "-deck.html" out
        let annot = replaceSuffix "-deck.pdf" "-annot.json" $ makeRelative publicDir out
        -- This is the right way to depend on an optional file. Just check for the
        -- files existence with the Shake function `doesFileExist`.
        exists <- doesFileExist annot
        when exists $ need [annot]
        need [src]
        let url = serverUrl </> makeRelative publicDir src
        putInfo $ "# chrome started ... (for " <> out <> ")"
        meta <- getGlobalMeta
        liftIO $ runExternal "chrome" url out meta
        putInfo $ "# chrome finished (for " <> out <> ")" -}
    --
    publicDir <//> "*-handout.html" %> \out -> do
      targets <- getDeps
      let src = lookupSource handouts out targets
      need [src]
      meta <- addMetaKeyValue "targets" targets <$> getGlobalMeta
      markdownToHtml htmlHandout meta getTemplate src out
    --
    publicDir <//> "*-page.html" %> \out -> do
      targets <- getDeps
      let src = lookupSource pages out targets
      need [src]
      meta <- addMetaKeyValue "targets" targets <$> getGlobalMeta
      markdownToHtml htmlPage meta getTemplate src out
    --
    publicDir <//> "*.css" %> \out -> do
      let src = makeRelative publicDir out
      putVerbose $ "# copy (for " <> out <> ")"
      copyFile' src out
      whenM (liftIO $ Dir.doesFileExist (src <.> "map")) $
        copyFile' (src <.> "map") (out <.> "map")
    --
    privateDir <//> "*-quest.html" %> \out -> withDiagnostics out $ do
      src <- lookupSource questions out <$> getDeps
      need [src]
      liftIO (questionDiagnostics src) >>= mapM_ (reportFor (Just out))
      meta <- getGlobalMeta
      renderQuestion meta src out
    --
    privateDir <//> "quest-catalog.html" %> \out -> do
      meta <- getGlobalMeta
      sources <- getQuestionSources
      need sources
      renderCatalog meta sources out
    --
    privateDir <//> "quest-catalog.xml" %> \out -> do
      sources <- getQuestionSources
      need sources
      qs <- liftIO $ mapM readQuestion sources
      renderXmlCatalog _qstExam qs out
    --
    privateDir <//> "*-exam.xml" %> \out -> do
      deps <- getDeps
      questionSrcs <- getQuestionSources
      let examSrc = lookupSource exams out deps
      need (examSrc : questionSrcs)
      exam <- liftIO $ readExam examSrc
      qs <- liftIO $ mapM readQuestion questionSrcs
      renderXmlCatalog (matchesExam exam) qs out
    --
    withTargetDocs "Build a browsable page of all questions (private/quest-catalog.html)." $
      phony "catalog" $ do
        need ["private/quest-catalog.html"]
    --
    (publicDir </> "exam-builder" </> "questions.json") %> \out -> withDiagnostics out $ do
      meta <- getGlobalMeta
      sources <- getQuestionSources
      need sources
      liftIO (concat <$> mapM questionDiagnostics sources) >>= mapM_ (reportFor (Just out))
      renderQuestionCatalogJson meta sources out
    --
    phony "exam-builder" $ do
      -- Build the full site first so all question media is provisioned into
      -- public/, then render the question catalog the web app consumes.
      need ["html", publicDir </> "exam-builder" </> "questions.json"]
    --
    withTargetDocs "Build Moodle XML of all questions and exams (private/quest-catalog.xml, private/*-exam.xml)." $
      phony "moodle-xml" $ do
        deps <- getDeps
        need ("private/quest-catalog.xml" : Map.keys (deps ^. exams))
    --
    indexFile %> \out -> do
      targetsPath <- liftIO targetsFile
      need [targetsPath]
      targets <- getDeps
      -- Per-source info is obtained via oracles (see addTargetInfoOracles),
      -- so the index is not rebuilt when only the body of a source changes.
      meta <- addMetaKeyValue "targets" targets <$> getGlobalMeta
      exists <- doesFileExist indexSource
      if exists
        then do
          need [indexSource]
          targetMeta <- addTargetInfo targets meta
          markdownToHtml htmlIndex targetMeta getTemplate indexSource out
          template <- getTemplate "template/index-generated.html"
          renderIndex template meta targets generatedIndex
        else do
          template <- getTemplate "template/index-generated.html"
          renderIndex template meta targets out
  --
  priority 3 $ do
    "**/*.css" %> \out -> do
      let src = out -<.> "scss"
      whenM (liftIO $ Dir.doesFileExist src) $ do
        need [src]
        putInfo $ "# sassc (for " <> out <> ")"
        -- command [] "sassc" [src, out]
        meta <- getGlobalMeta
        liftIO $ runExternalForSVG "sassc" src out meta
    --
    "**/*.plantuml.svg" %> \out -> do
      let src = dropExtension out
      need [src]
      putInfo $ "# plantuml (for " <> out <> ")"
      meta <- getGlobalMeta
      liftIO $ runExternalForSVG "plantuml" src out meta
    -- liftIO $ Dir.renameFile (src -<.> "svg") out
    --
    "**/*.mmd.svg" %> \out -> do
      let src = dropExtension out
      need [src]
      putInfo $ "# mermaid (for " <> out <> ")"
      -- mermaid ["-i", src, "-o", out] (Just out)
      meta <- getGlobalMeta
      liftIO $ runExternalForSVG "mermaid" src out meta
    --
    "**/*.dot.svg" %> \out -> do
      let src = dropExtension out
      need [src]
      putInfo $ "# dot (for " <> out <> ")"
      -- dot ["-o" ++ out, src] (Just out)
      meta <- getGlobalMeta
      liftIO $ runExternalForSVG "dot" src out meta
    --
    "**/*.gnuplot.svg" %> \out -> do
      let src = dropExtension out
      need [src]
      putInfo $ "# gnuplot (for " <> out <> ")"
      -- gnuplot ["-e", "\"set output '" ++ out ++ "'\"", src] (Just out)
      meta <- getGlobalMeta
      liftIO $ runExternalForSVG "gnuplot" src out meta
    --
    "**/*.d2.svg" %> \out -> do
      let src = dropExtension out
      need [src]
      putInfo $ "# d2 (for " <> out <> ")"
      meta <- getGlobalMeta
      liftIO $ runExternalForSVG "d2" src out meta
    --
    "**/*.tex.svg" %> \out -> do
      let src = dropExtension out
      let pdf = src -<.> ".pdf"
      let dir = takeDirectory src
      need [src]
      meta <- getGlobalMeta
      liftIO $ runExternal "pdflatex" src dir meta
      liftIO $ runExternalForSVG "pdf2svg" pdf out meta
      liftIO (Dir.removeFile pdf `catch` (\(SomeException _) -> return ()))
  --
  -- Catch all. Just copy project/* to public/*. This nicely handles ALL
  -- resources. Just `need` them where you need them.
  priority 2 $
    publicDir <//> "//" %> \out -> do
      let src = makeRelative publicDir out
      putVerbose $ "# copy (for " <> out <> ")"
      copyFile' src out
  --

  withTargetDocs "Build filtered chatty markdown files (for `decker chatty` upload)." $
    phony "chatty" $ do
      meta <- getGlobalMeta
      deps <- getDeps
      -- only non-draft decks and pages; drops solution content for upcoming lectures (-l)
      publishable <- filterPublishable meta (Map.elems (deps ^. decks) <> Map.elems (deps ^. pages))
      liftIO $ tryRemoveDirectory "chatty"
      sources <- withIndexSource publishable
      generateChattyMarkdown meta sources
  --
  withTargetDocs "Build PDF versions of all decks (*-deck.md)." $
    phony "pdf" $ do
      need ["support"]
      getDeps >>= needTargets decksPdf
  --
  withTargetDocs "Build PDF versions of all pages (*-page.md)." $
    phony "page-pdf" $ do
      need ["support"]
      getDeps >>= needTargets pagesPdf
  --
  withTargetDocs "Copy static file to public dir." $
    phony "static-files" $ do
      deps <- getDeps
      need $ Map.keys (deps ^. static)
  --
  withTargetDocs "Print the directories of the project and where its resources come from." $
    phony "info" $ do
      project <- liftIO $ Dir.canonicalizePath projectDir
      meta <- getGlobalMeta
      deps <- getDeps
      resources <- liftIO $ deckerResources meta
      liftIO $ do
        putStrLn $ "\nproject directory: " ++ project
        putStrLn $ "public directory: " ++ publicDir
        putStrLn $ "support directory: " ++ supportDir
        putStrLn $ "transient directory: " ++ transient
        putStrLn $ "template source: " <> show resources
  --
  withTargetDocs "Like info, and also print the global meta data." $
    phony "more-info" $ do
      need ["info"]
      meta <- getGlobalMeta
      liftIO $ do
        putStrLn "\ntop level meta data:\n"
        putStrLn (groom meta)
  --
  withTargetDocs "Like more-info, and also print all sources and targets." $
    phony "even-more-info" $ do
      need ["more-info"]
      deps <- getDeps
      liftIO $ do
        putStrLn "\ndependencies:\n"
        putStrLn (groom deps)
  --
  withTargetDocs "Copy runtime support files to public dir." $
    phony "support" $ do
      deps <- getDeps
      need [indexFile, "static-files"]
      -- Resources and their locations are now recorded in deps. Well, no more.
      -- Now use a version file containing the commit hash.
      -- need $ Map.keys (deps ^. resources)
      -- putNormal $ "needing: " <> (supportDir </> deckerGitCommitId)
      unless devRun $ need [supportDir </> deckerGitCommitId]
  --
  withTargetDocs "Publish the public dir to the configured destination using rsync. `decker publish pdf page-pdf handouts` also publishes deck PDFs, page PDFs and handouts." $
    phony "publish" $ do
      meta <- getGlobalMeta
      context <- actionContext
      let flags = context ^. extra
      -- check before -l cleans out the public dir
      extras <- either fail return $ publishExtras meta
      case lookupMeta "publish.rsync.destination" meta of
        Just (destination :: String) -> do
          if LectureFlag `elem` flags
            then do
              -- clean out the public dir
              liftIO $ runClean False
              -- includes index and static resources
              need ["support"]
              deps <- getDeps
              let deckSrcs = Map.elems $ deps ^. decks
              let pageSrcs = Map.elems $ deps ^. pages
              selected <- buildIndex (publicDir </> "index.json") meta (deckSrcs <> pageSrcs)
              let decks = calcTargets deckSuffix deckHTMLSuffix selected
              let pages' = calcTargets pageSuffix pageHTMLSuffix selected
              need (Map.keys decks <> Map.keys pages' <> extras selected)
              createPublicManifest
              let src = publicDir ++ "/"
              liftIO $ runExternal "rsync" src destination meta
              -- sync the annotated markdown of the published (non-draft) decks and pages
              syncChattyVectorStore meta selected
            else do
              need ["support"]
              deps <- getDeps
              needTargets' [decks, pages] deps
              need $ extras (Map.elems $ deps ^. decks)
              createPublicManifest
              let src = publicDir ++ "/"
              liftIO $ runExternal "rsync" src destination meta
        Nothing -> putError "publish.rsync.destination not configured"

-- | The extra kinds of targets that `decker publish` builds on request, as the
-- source suffix and the target suffix.
publishKinds :: [(String, (String, String))]
publishKinds =
  [ ("pdf", (deckSuffix, deckPDFSuffix)),
    ("page-pdf", (pageSuffix, pagePDFSuffix)),
    ("handouts", (deckSuffix, handoutHTMLSuffix))
  ]

-- | Reads `publish.include`, a list like `[pdf, handouts]` or a string like
-- `pdf,handouts`, and returns a function that maps sources to the extra
-- targets to publish. Fails on unknown kinds.
publishExtras :: Meta -> Either String ([FilePath] -> [FilePath])
publishExtras meta =
  case partitionEithers (map lookupKind kinds) of
    ([], suffixes) -> Right $ \sources -> concatMap (\(from, to) -> Map.keys $ calcTargets from to sources) suffixes
    (unknown, _) ->
      Left $
        "publish: unknown kind(s): "
          <> intercalate ", " unknown
          <> ". Known kinds: "
          <> intercalate ", " (map fst publishKinds)
  where
    key = "publish.include"
    kinds =
      fromMaybe [] $
        (lookupMeta key meta :: Maybe [String])
          <|> (words . map (\c -> if c == ',' then ' ' else c) <$> (lookupMeta key meta :: Maybe String))
    lookupKind kind = maybe (Left kind) Right $ lookup kind publishKinds

createPublicManifest :: Action ()
createPublicManifest = do
  let manifestPath = publicDir <> "/" <> "manifest.json"
  putNormal $ "# writing manifest (to " <> manifestPath <> ")"
  liftIO $ writeFile manifestPath "" -- make sure manifest.json is listed in the manifest
  liftIO $ createDirectoryIfMissing True publicDir
  allFiles <- liftIO $ fastGlobFiles' [] (const True) publicDir
  allFilesWithMeta <- Map.fromList <$> mapM readMeta allFiles
  liftIO $ encodeFile manifestPath allFilesWithMeta
  where
    readMeta file = do
      modTime <- liftIO $ Dir.getModificationTime file
      size <- liftIO $ getFileSize file
      return (stripPublic file, (formatShow iso8601Format modTime, size))
    stripPublic path = fromMaybe path $ stripPrefix "public/" path

waitForYes :: IO ()
waitForYes = do
  threadDelay 1000
  putStr "\nDecker server running. Push ENTER to terminate."
  hFlush stdout
  _ <- getLine
  putStr "Terminate server? (y/N): "
  hFlush stdout
  input <- getLine
  unless (input == "y") waitForYes

extractFast (DeckerExecutable path) = do
  putStrLn $ "extractFast: extracting from executable: " <> path
  extractResourceEntries (path </> "support") supportDir
extractFast (LocalDir path) = do
  putStrLn $ "extractFast: extracting from local dir: " <> path
  from <- parseRelDir (path </> "support")
  to <- parseRelDir supportDir
  copyDirRecur from to
extractFast source = putStrLn $ "extractFast: saw: " <> show source
