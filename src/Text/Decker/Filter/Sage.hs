{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Compiles SageMathCell blocks.
--
-- A div with class @sageCell@ becomes an iframe that shows a generated page.
-- That page loads SageMathCell, which turns the div's code blocks into
-- editable cells that are evaluated on the public SageMathCell server. The
-- code blocks of one div are linked: they share one session. The other
-- content of the div (text, math) is shown between the cells.
module Text.Decker.Filter.Sage (compileSageCells) where

import Control.Concurrent (withMVar)
import Control.Exception (throwIO)
import Data.Aeson qualified as Aeson
import Data.List qualified as List
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import HTMLEntities.Text qualified as HTML
import NeatInterpolation (text)
import Relude
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath.Posix
import Text.Decker.Filter.Attrib
import Text.Decker.Filter.CRC32
import Text.Decker.Filter.Local (writerHtmlOptions)
import Text.Decker.Filter.Media (iframeBlock, mkContainer)
import Text.Decker.Filter.Monad
import Text.Decker.Internal.Common
import Text.Decker.Internal.Diagnostics (warning)
import Text.Decker.Internal.Exception (DeckerException (..))
import Text.Decker.Internal.Helper
import Text.Decker.Internal.Meta (fromPandocMeta', getMetaValue, lookupMetaOrElse, lookupMetaOrFail)
import Text.Pandoc hiding (lookupMeta)
import Text.Pandoc.Walk
import Text.Printf (printf)
import Text.URI qualified as URI

-- | Replaces each div with class @sageCell@ by an iframe that shows the
-- generated SageMathCell page. Runs before the media filter, which would turn
-- the code blocks into media.
compileSageCells :: Pandoc -> Filter Pandoc
compileSageCells = walkM sageFilter

sageFilter :: Block -> Filter Block
sageFilter (Div attr@(_, classes, _) blocks)
  | "sageCell" `elem` classes = compileSageCell attr blocks
sageFilter block = return block

-- | The languages SageMathCell is asked to offer, by code block class. The
-- value is the class of the generated div, which selects the language.
sageLanguages :: [(Text, Text)]
sageLanguages =
  [("sage", "sage"), ("python", "python"), ("r", "rr"), ("rr", "rr"), ("octave", "octave")]

compileSageCell :: Attr -> [Block] -> Filter Block
compileSageCell attr blocks = do
  meta' <- gets meta
  let docPath = lookupMetaOrFail "decker.doc-path" meta' :: FilePath
  let labels = sageLabels (lookupMetaOrElse "en" "lang" meta')
  server <- sageServer (lookupMetaOrElse defaultServer "sage.server" meta')
  cells <- walkM (computeDiv docPath) blocks
  let body = renderHtml (walk plainMath cells)
  let support = toText $ makeRelativeTo (takeDirectory docPath </> renderedCodeDir) "support"
  let math = maybe Aeson.Null fromPandocMeta' (getMetaValue "math" meta')
  let page = sagePage labels server support (jsonScript math) body
  path <- writeSagePage docPath page
  uri <- URI.mkURI (toText path)
  runAttr attr $ do
    dropClass "sageCell"
    -- The page needs a fixed height; it does not scale with the width.
    defaultAttribute "width" "100%"
    defaultAttribute "height" "500px"
    media <- iframeBlock uri (title labels) []
    attribs <- do
      injectBorder
      injectClasses ["media"]
      takeUsual
      extractAttr
    return $ mkContainer attribs [media]

-- | Sets an attribute of the source side, unless it is already set.
defaultAttribute :: Text -> Text -> Attrib ()
defaultAttribute key value = do
  kvs <- srcAttributes
  unless (isJust (List.lookup key kvs)) $ pushAttribute (key, value)

-- | Turns a code block into the div SageMathCell reads the code from. The
-- code is the div's escaped text, so code containing HTML stays intact.
computeDiv :: FilePath -> Block -> Filter Block
computeDiv docPath (CodeBlock (_, classes, _) code) = do
  lang <- case (List.find ((`elem` map fst sageLanguages) . fst) known, classes) of
    (Just (_, l), _) -> return l
    (Nothing, []) -> return "sage"
    (Nothing, c : _) -> do
      reportF
        $ warning
          "sage-unknown-language"
          docPath
          Nothing
          ( "Sage cell: code block language "
              <> c
              <> " is not one of sage, python, r, octave; it runs as sage"
          )
      return "sage"
  return
    $ RawBlock "html"
    $ "<div class=\"compute "
    <> lang
    <> "\">"
    <> HTML.text code
    <> "</div>"
  where
    known = mapMaybe (\c -> (c,) <$> List.lookup c sageLanguages) classes
computeDiv _ block = return block

-- | Writes math as plain TeX text, which the MathJax of SageMathCell typesets.
plainMath :: Inline -> Inline
plainMath (Math InlineMath tex) = Str $ "\\(" <> tex <> "\\)"
plainMath (Math DisplayMath tex) = Str $ "\\[" <> tex <> "\\]"
plainMath inline = inline

renderHtml :: [Block] -> Text
renderHtml blocks =
  case runPure (writeHtml5String writerHtmlOptions (Pandoc nullMeta blocks)) of
    Right html -> html
    Left err -> error $ "Cannot render Sage cell: " <> show err

-- | The texts of a cell, in the deck's language.
data Labels = Labels
  { evaluate :: Text,
    title :: Text,
    -- | Shown instead of the cells if SageMathCell cannot be loaded. Followed
    -- by the server URL.
    unreachable :: Text
  }

sageLabels :: Text -> Labels
sageLabels lang
  | "de" `Text.isPrefixOf` lang =
      Labels
        "Auswerten"
        "Interaktive Demo mit SageMath"
        "Der Code kann nicht ausgeführt werden, da dieser SageMathCell-Server nicht erreichbar ist:"
  | otherwise =
      Labels
        "Evaluate"
        "Interactive demo with SageMath"
        "The code cannot be run, because this SageMathCell server cannot be reached:"

defaultServer :: Text
defaultServer = "https://sagecell.sagemath.org"

-- | The SageMathCell server (@sage.server@), without a trailing slash. Its
-- scripts are loaded from there, and it runs the code.
sageServer :: Text -> Filter Text
sageServer url
  | valid = return $ Text.dropWhileEnd (== '/') url
  | otherwise =
      liftIO
        $ throwIO
        $ ResourceException
        $ "sage.server must be an http or https URL: "
        <> toString url
  where
    valid =
      any (`Text.isPrefixOf` url) ["https://", "http://"]
        && Text.all (\c -> c > ' ' && c `notElem` ("\"'<>\\" :: String)) url

-- | The origin (scheme, host and port) of a URL.
origin :: Text -> Text
origin url =
  let (scheme, rest) = Text.breakOn "://" url
   in scheme <> "://" <> Text.takeWhile (/= '/') (Text.drop 3 rest)

-- | Writes the page next to the rendered code of the document. The name
-- depends on the content, so an unchanged cell is not written again.
writeSagePage :: FilePath -> Text -> Filter FilePath
writeSagePage docPath page = do
  -- The disposition prevents a collision between the concurrent deck and
  -- handout builds.
  disp <- show <$> gets dispo
  let crc = printf "%08x" (calc_crc32 $ disp <> toString page) :: String
  let path = takeDirectory docPath </> renderedCodeDir </> takeBaseName docPath <> "-sage-" <> crc <.> "html"
  mutex <- gets codeMutex
  liftIO
    $ withMVar
      mutex
      ( \_ -> do
          exists <- doesFileExist path
          unless exists $ do
            createDirectoryIfMissing True (takeDirectory path)
            tmp <- uniqueTransientFileName path
            Text.writeFile tmp page
            safeRenameFile tmp path
            putStrLn $ "# write (" <> path <> ")"
      )
  return path

-- | JSON for a script element: @<@ only occurs in strings, where it is escaped,
-- so the JSON cannot close the element.
jsonScript :: Aeson.Value -> Text
jsonScript = Text.replace "<" "\\u003c" . decodeUtf8 . Aeson.encode

-- | The page of a Sage cell. The Content-Security-Policy only allows scripts of
-- the Decker server and SageMathCell, which blocks the Google Analytics script
-- that embedded_sagecell.js inserts. Decker's MathJax is loaded first, so
-- SageMathCell does not load its own from a CDN. sage-cell.js also copies the
-- fonts of the embedding slide. (3D plots are shown in iframes of the
-- SageMathCell server, which the policy does not apply to.) If SageMathCell
-- cannot be loaded, the code is shown as text, below a message.
sagePage :: Labels -> Text -> Text -> Text -> Text -> Text
sagePage labels server support math body =
  let evaluateLabel = evaluate labels
      unreachableMessage = HTML.text (unreachable labels)
      serverUrl = HTML.text server
      serverOrigin = HTML.text (origin server)
   in [text|
    <!DOCTYPE html>
    <html>
    <head>
    <meta charset="UTF-8">
    <meta http-equiv="Content-Security-Policy" content="script-src 'self' 'unsafe-inline' $serverOrigin">
    <style>
    html, body {
      background-color: white;
      border: 0;
      padding: 0;
      margin: 0;
      overflow-x: hidden;
      overflow-y: auto;
      width: 100vw;
      height: 100vh;
      font-size: 24px;
    }
    body {
      padding: 10px;
      box-sizing: border-box;
    }
    .sagecell {
      font-size: 20px;
    }
    button.sagecell_evalButton {
      font-size: 20px;
      margin-bottom: 30px;
      outline: none;
    }
    .sagecell .CodeMirror-scroll {
      max-height: 100em !important;
    }
    /* code as plain text until SageMathCell replaces it by its editor */
    div.compute:not(.sagecell) {
      visibility: hidden;
      white-space: pre;
      font-family: monospace;
    }
    /* SageMathCell could not be loaded: show the code as text */
    .sage-offline-message {
      display: none;
    }
    .sage-offline .sage-offline-message {
      display: block;
      margin: 0 0 1em 0;
      padding: 0.5em;
      border-left: 4px solid #c00;
      background-color: #fee;
    }
    .sage-offline div.compute {
      visibility: visible;
      font-size: 20px;
      margin: 0 0 1em 0;
      padding: 0.5em;
      border: 1px solid #ccc;
      background-color: #f8f8f8;
      overflow-x: auto;
    }
    </style>
    <script type="application/json" id="sage-math">$math</script>
    <script src="$support/js/sage-cell.js"></script>
    <script src="$support/vendor/mathjax/tex-svg-nofont.js"></script>
    <script src="$serverUrl/static/embedded_sagecell.js"></script>
    <script>
    if (!window.sagecell) {
      document.documentElement.classList.add("sage-offline");
    } else for (const [cls, languages] of [
      ["sage", ["sage", "python", "r", "octave"]],
      ["python", ["python", "sage", "r", "octave"]],
      ["rr", ["r", "sage", "python", "octave"]],
      ["octave", ["octave", "sage", "python", "r"]],
    ]) {
      sagecell.makeSagecell({
        inputLocation: "div.compute." + cls,
        evalButtonText: "$evaluateLabel",
        linked: true,
        languages,
        hide: ["fullScreen"],
      });
    }
    </script>
    </head>
    <body>
    <p class="sage-offline-message">$unreachableMessage <a href="$serverUrl" target="_blank">$serverUrl</a></p>
    $body
    </body>
    </html>
  |]
