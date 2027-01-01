{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Text.Decker.Internal.PdfExport where

import Control.Lens ((^?))
import Control.Monad (join)
import Control.Monad.Trans (liftIO)
import Data.Aeson as AE
import Data.Aeson.Lens (key, _String)
import Data.Aeson.Types
import Data.ByteString (writeFile)
import Data.ByteString.Base64 as B64
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (ByteString)
import Data.Functor ((<&>))
import Data.Text (unpack)
import Network.Socket (withSocketsDo)
import Network.WebSockets qualified as WS
import Network.Wreq
import Prelude (Bool (..), Double, Either (..), IO, Int, Maybe (..), Show, String, concat, putStrLn, return, show, ($), (&&), (+), (++), (.), (/=), (==))

-- This listens to a websocket recieving all messages until a message fullfills the check.
-- Then it returns the data calculated by the check function
waitForMessage :: (WS.WebSocketsData a, Show a) => (a -> Maybe b) -> WS.ClientApp b
waitForMessage check conn = do
    msg <- WS.receiveData conn
    -- For debugging incomming messages uncommend this line:
    -- liftIO $ print msg
    case check msg of
        Nothing -> waitForMessage check conn
        Just x -> return x

-- This listens to a websocket recieving all messages until a message fullfills (Left) the check.
-- Then it returns the data given by Left. Also gives the check function context passed by (Right), that needs to be initialized.
waitForMessageEither :: (WS.WebSocketsData a, Show a) => (a -> c -> Either b c) -> c -> WS.ClientApp b
waitForMessageEither check last conn = do
    msg <- WS.receiveData conn
    -- For debugging incomming messages uncommend this line:
    -- liftIO $ print msg
    case check msg last of
        Left x -> do
            return x
        Right x -> do
            waitForMessageEither check x conn

-- How a kind of document is exported: what to append to its URL, the
-- JavaScript function that resolves once the document is ready to print, and
-- the parameters for Page.printToPDF.
data PdfStyle = PdfStyle
    { pdfUrlSuffix :: String
    , pdfReadyFunction :: String
    , pdfPrintParams :: [Pair]
    }

-- A Reveal.js deck. Reveal lays out the slides for printing with `?print-pdf`.
-- Decker's print plugin then finishes the layout (e.g. scales down overfull
-- slides), sets `window.deckerPdfReady` and fires `decker-pdf-ready` on the
-- document.
-- NOTE: The ready function freezes on documents that are not Decker decks.
deckPdfStyle :: PdfStyle
deckPdfStyle =
    PdfStyle
        { pdfUrlSuffix = "?print-pdf#/"
        , pdfReadyFunction =
            concat
                [ "() => new Promise((resolve) => {"
                , -- never resolve in contexts left over from the blank tab
                  "  if (location.protocol === 'about:') return;"
                , "  if (window.deckerPdfReady) return resolve();"
                , "  document.addEventListener('decker-pdf-ready', () => resolve(), { once: true });"
                , "})"
                ]
        , pdfPrintParams =
            [ "displayHeaderFooter" .= False
            , "preferCSSPageSize" .= True
            , -- paints the @page background into the page margins
              "printBackground" .= True
            ]
        }

-- A page (*-page.html). It is printed as it is, on A4 unless its CSS sets an
-- @page size. `?print-pdf` tells the page's scripts that it is printed (e.g.
-- links to other documents are pointed to their PDFs, see pdf-links.js). The ready function waits for the fonts and, if the page contains
-- math, for MathJax to finish the initial typesetting. MathJax is waited for at
-- most 10 seconds to appear and 30 seconds to typeset, so a page whose MathJax
-- fails to load is still exported.
pagePdfStyle :: PdfStyle
pagePdfStyle =
    PdfStyle
        { pdfUrlSuffix = "?print-pdf"
        , pdfReadyFunction =
            concat
                [ "async () => {"
                , -- never resolve in contexts left over from the blank tab
                  "  if (location.protocol === 'about:') return new Promise(() => {});"
                , "  const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));"
                , "  const mathjax = () => window.MathJax && window.MathJax.startup && window.MathJax.startup.promise;"
                , "  await document.fonts.ready;"
                , "  if (document.querySelector('.math')) {"
                , "    const deadline = Date.now() + 10000;"
                , "    while (!mathjax() && Date.now() < deadline) await sleep(100);"
                , "    if (mathjax()) await Promise.race([window.MathJax.startup.promise, sleep(30000)]);"
                , "  }"
                , "}"
                ]
        , pdfPrintParams =
            [ "displayHeaderFooter" .= False
            , "preferCSSPageSize" .= True
            , "printBackground" .= True
            , "paperWidth" .= (8.27 :: Double)
            , "paperHeight" .= (11.69 :: Double)
            ]
        }

-- This method exports the given revealJS page found at baseUrl to a file specified by out.
-- For the exporting a connection to a chrome remote debugging port at chromeHost:chromePort is used.
-- Chrome freezes on concurrent exports, so callers have to run only one export at a time.
--
-- A description of the chrome debugging API can be found here:
-- https://chromedevtools.github.io/devtools-protocol/ or https://github.com/ChromeDevTools/devtools-protocol/?tab=readme-ov-file
exportPdf :: String -> String -> String -> Int -> IO ()
exportPdf = exportPdfWith deckPdfStyle

-- Exports the page (*-page.html) found at baseUrl to the file out, like 'exportPdf'.
exportPagePdf :: String -> String -> String -> Int -> IO ()
exportPagePdf = exportPdfWith pagePdfStyle

exportPdfWith :: PdfStyle -> String -> String -> String -> Int -> IO ()
exportPdfWith style baseUrl out chromeHost chromePort = do
    let url = baseUrl ++ pdfUrlSuffix style
    putStrLn $ "[PDF-Export] [" ++ url ++ "] Creating new tab!"
    -- Create a new chrome tab with page `about:blank` loaded.
    -- NOTE: You need to load here another page than the one you want to export.
    -- If you don't the site will not be correctly reloaded by chrome later on, so that important events will not be send.
    creationResponse <- put ("http://" ++ chromeHost ++ ":" ++ show chromePort ++ "/json/new?" ++ "about:blank") (toJSON (object []))

    let maybeId = creationResponse ^? responseBody . key "id" . _String <&> Data.Text.unpack
    case maybeId of
        Just id -> do
            get ("http://" ++ chromeHost ++ ":" ++ show chromePort ++ "/json/activate/" ++ id)

            putStrLn $ "[PDF-Export] [" ++ url ++ "] Open websocket connection at '" ++ chromeHost ++ ":" ++ show chromePort ++ "/devtools/page/" ++ id ++ "'!"
            pdfData <- withSocketsDo $ WS.runClient chromeHost chromePort ("/devtools/page/" ++ id) $ exportPdfWebsocketHandler style url id
            putStrLn $ "[PDF-Export] [" ++ url ++ "] Closing websocket connection at '" ++ chromeHost ++ ":" ++ show chromePort ++ "/devtools/page/" ++ id ++ "'!"

            get ("http://" ++ chromeHost ++ ":" ++ show chromePort ++ "/json/close/" ++ id)
            case pdfData of
                Just pdfData -> do
                    putStrLn $ "[PDF-Export] [" ++ url ++ "] Writing PDF to '" ++ out ++ "'!"
                    let byteData = B64.decodeLenient (BS8.pack pdfData)
                    writeFile out byteData
                    putStrLn $ "[PDF-Export] [" ++ url ++ "] Finished PDF export!"
                Nothing -> do
                    liftIO $ putStrLn $ "[PDF-Export] [" ++ url ++ "] Error while connecting to websocket for url " ++ url ++ "!"
                    return ()
        Nothing -> do
            putStrLn $ "[PDF-Export] [" ++ url ++ "] Chrome did not open a new tab!"
            return ()

-- Chrome remote debugging websocket pdf export connection handling function.
-- This function handles a websocket connection to export the given url using the chrome tab (targetId).
exportPdfWebsocketHandler :: PdfStyle -> String -> String -> WS.ClientApp (Maybe String)
exportPdfWebsocketHandler style url targetID conn = do
    let mId = 1
    connectionData <- establishConnection targetID mId conn -- one message
    putStrLn $ "[PDF-Export] [" ++ url ++ "] Websocket connected to target tab!"
    case connectionData of
        Just (sessionId, frameId) -> do
            let mId = 2
            executionContexts <- setupChromeContext url sessionId mId conn -- four messages
            putStrLn $ "[PDF-Export] [" ++ url ++ "] Chrome executionContexts detected!"
            let mId = 6
            nextExecContext <- navigateToSite frameId url sessionId mId conn -- one message
            putStrLn $ "[PDF-Export] [" ++ url ++ "] Chrome navigated to site!"
            let mId = 7
            nextMessageId <- waitForPdfReady (pdfReadyFunction style) (nextExecContext : executionContexts) sessionId mId conn
            putStrLn $ "[PDF-Export] [" ++ url ++ "] Side ready for pdf export!"
            result <- websocketRequestPdf (pdfPrintParams style) sessionId nextMessageId conn
            putStrLn $ "[PDF-Export] [" ++ url ++ "] PDF data received!"
            return result
        _ -> return Nothing

-- Attaches this websocket connection to the given tab specified by targetId.
-- Sends only one message to the websocket.
-- Returns the sessionId and frameId.
establishConnection :: String -> Int -> WS.ClientApp (Maybe (String, String))
establishConnection targetID mId conn = do
    let discover = AE.encode $ object ["method" .= ("Target.attachToTarget" :: String), "params" .= object ["targetId" .= targetID, "flatten" .= True], "id" .= mId]
    WS.sendTextData conn discover

    frameId <- waitForMessage attachedToTargetExtractFrameId conn
    sessionId <- waitForMessage (sessionIdResponse mId) conn

    return $ Just (sessionId, frameId)
  where
    -- Waits for a message with the specific message ID and if found returns the sessionId stored in the message
    sessionIdResponse :: Int -> ByteString -> Maybe String
    sessionIdResponse mId recievedData = do
        decodedData <- AE.decode recievedData :: Maybe Object
        id <- join $ parseMaybe getResultId decodedData
        if id == mId
            then join $ parseMaybe getSessionIdFromResult decodedData
            else Nothing

    -- Extracts the targetID from a json object
    getTargetId :: Object -> Parser (Maybe String)
    getTargetId obj = do
        params <- obj .: "params"
        targetInfo <- params .: "targetInfo"
        targetInfo .: "targetId"

    -- Waits for a message that specifies the targetId in a targetInfo parameter
    attachedToTargetExtractFrameId :: ByteString -> Maybe String
    attachedToTargetExtractFrameId message = do
        result <- AE.decode message :: Maybe Object
        join $ parseMaybe getTargetId result

getResultId :: Object -> Parser (Maybe Int)
getResultId obj = obj .: "id"

getSessionIdFromResult :: Object -> Parser (Maybe String)
getSessionIdFromResult obj = do
    result <- obj .: "result"
    sessionId <- result .: "sessionId"
    return $ Just sessionId

-- The general websocket result that is send in response to all requests
data WebsocketResult = WebsocketResult
    { mId :: Int
    , result :: Object
    , sessionId :: String
    }
    deriving (Show)

instance FromJSON WebsocketResult where
    parseJSON = withObject "WebsocketResult" decodeWebsocketResult

-- Parse a WebsocketResult from a json message
decodeWebsocketResult :: Object -> Parser WebsocketResult
decodeWebsocketResult obj = do
    mId <- obj .: "id"
    result <- obj .: "result"
    sessionId <- obj .: "sessionId"
    return (WebsocketResult{mId = mId, result = result, sessionId = sessionId})

-- Setup the browser context and returns a list of all executionContextIds and the corresponding frameIds
-- This makes 4 requests
setupChromeContext :: String -> String -> Int -> WS.ClientApp [(Int, String)]
setupChromeContext url sessionId mId conn = do
    -- Enable runtime event reporting
    let runtimeEnable = AE.encode (object ["method" .= ("Runtime.enable" :: String), "id" .= mId, "sessionId" .= sessionId])
    WS.sendTextData conn runtimeEnable

    -- All existing executionContexts are reported before the message response is send back
    (executionContextMessage, resultMessage) <- waitForMessageEither (executionContextCreatedMessageOnStart mId sessionId) [] conn

    -- Disable browser cache
    let cacheDisable = AE.encode (object ["method" .= ("Network.setCacheDisabled" :: String), "params" .= object ["cacheDisabled" .= True], "id" .= (mId + 1), "sessionId" .= sessionId])
    WS.sendTextData conn cacheDisable
    waitForMessage (messageResponse (mId + 1)) conn

    -- Enables page events reporting
    let pageReportingEnabled = AE.encode (object ["method" .= ("Page.enable" :: String), "id" .= (mId + 2), "sessionId" .= sessionId])
    WS.sendTextData conn pageReportingEnabled
    waitForMessage (messageResponse (mId + 2)) conn

    -- Export in light mode, independent of the system's color scheme (headless
    -- Chrome follows it). A fixed `colorscheme` in the deck's meta still wins.
    let lightMode = AE.encode (object ["method" .= ("Emulation.setEmulatedMedia" :: String), "params" .= object ["features" .= [object ["name" .= ("prefers-color-scheme" :: String), "value" .= ("light" :: String)]]], "id" .= (mId + 3), "sessionId" .= sessionId])
    WS.sendTextData conn lightMode
    waitForMessage (messageResponse (mId + 3)) conn

    return executionContextMessage

-- Navigates the given tab (frameId) to the given side (url) and returns the executionContextId and frameId
-- This makes 1 request
navigateToSite :: String -> String -> String -> Int -> WS.ClientApp (Int, String)
navigateToSite frameId url sessionId mId conn = do
    let jsonMessage = AE.encode (object ["method" .= ("Page.navigate" :: String), "params" .= object ["url" .= url, "frameId" .= frameId], "id" .= mId, "sessionId" .= sessionId])
    WS.sendTextData conn jsonMessage
    {- Every page navigation will create a new executionContextId.          -
     - We therefore get a new Runtime.executionContextCreated event from    -
     - which we can read the new executionContext and frameId.              -}
    newContext <- waitForMessage (executionContextCreatedMessage sessionId (Just frameId)) conn

    -- Wait for the page to become loaded.
    -- NOTE: This event is only fired if we navigate from another side to this side.
    -- Therefore this method freezes if called with the url of the side this frame is already on!
    waitForMessage (loadEventFired sessionId) conn
    return newContext

-- Waits for the pdf to become ready to render. This executes the ready function in all executionContexts and waits for the first function to return.
-- This therefore makes count executionContexts + 1 requests
-- Returns the next message ID.
-- NOTE: This may freeze if the ready function never resolves (see 'deckPdfStyle').
waitForPdfReady :: String -> [(Int, String)] -> String -> Int -> WS.ClientApp Int
waitForPdfReady jsWaitForReadyFunction executionContextId sessionId requestCounter conn = do
    -- Sends a function to be executed to all execution contexts and then waits for the first to finish
    messagesSend <- sendWaitForReadyMessage executionContextId sessionId requestCounter conn
    (expectedId, executionContextId, frameId, message) <- waitForMessage (messageResponses messagesSend) conn

    -- Checks that the fonts are loaded (May not be needed)
    let jsWaitForFontsFunction :: String = "() => { return document.fonts.ready; }"
    let jsonMessage = AE.encode (object ["method" .= ("Runtime.callFunctionOn" :: String), "params" .= object ["functionDeclaration" .= jsWaitForFontsFunction, "executionContextId" .= executionContextId, "returnByValue" .= True, "awaitPromise" .= True, "userGesture" .= True], "id" .= (requestCounter + 1), "sessionId" .= sessionId])
    WS.sendTextData conn jsonMessage
    response <- waitForMessage (messageResponse (requestCounter + 1)) conn

    return $ requestCounter + 2
  where
    sendWaitForReadyMessage :: [(Int, String)] -> String -> Int -> WS.ClientApp [(Int, Int, String)]
    sendWaitForReadyMessage ((executionContextId, frameId) : remainder) sessionId mId conn = do
        let jsonMessage = AE.encode (object ["method" .= ("Runtime.callFunctionOn" :: String), "params" .= object ["functionDeclaration" .= jsWaitForReadyFunction, "executionContextId" .= executionContextId, "returnByValue" .= True, "awaitPromise" .= True, "userGesture" .= True], "id" .= mId, "sessionId" .= sessionId])

        WS.sendTextData conn jsonMessage

        remainding <- sendWaitForReadyMessage remainder sessionId (mId + 1) conn
        return $ (mId, executionContextId, frameId) : remainding
    sendWaitForReadyMessage _ _ _ _ = return []

pdfResponseDataParser :: Object -> Parser String
pdfResponseDataParser obj = obj .: "stream"

pdfResponsePdfParser :: Object -> Parser String
pdfResponsePdfParser obj = obj .: "data"

-- Requests the pdf and returns it as base64 string
websocketRequestPdf :: [Pair] -> String -> Int -> WS.ClientApp (Maybe String)
websocketRequestPdf printParams sessionId requestCounter conn = do
    let pagePrintPdf = AE.encode (object ["method" .= ("Page.printToPDF" :: String), "params" .= object printParams, "id" .= requestCounter, "sessionId" .= sessionId])
    WS.sendTextData conn pagePrintPdf

    pdfResponse <- waitForMessage (messageResponse requestCounter) conn
    let pdfData = parseMaybe pdfResponsePdfParser $ result pdfResponse
    return pdfData

loadEventFired :: String -> ByteString -> Maybe ()
loadEventFired sessionId message = do
    result <- AE.decode message :: Maybe Object
    join $ parseMaybe (checkLoadEventFired sessionId) result
  where
    checkLoadEventFired :: String -> Object -> Parser (Maybe ())
    checkLoadEventFired testSessionId obj = do
        sessionId <- obj .: "sessionId"
        method <- obj .: "method"
        if sessionId == testSessionId && method == ("Page.loadEventFired" :: String)
            then return $ Just ()
            else return Nothing

getContextAndFrameIdFromContextCreationMessage :: String -> Maybe String -> Object -> Parser (Maybe (Int, String))
getContextAndFrameIdFromContextCreationMessage testSessionId testFrameId obj = do
    sessionId <- obj .: "sessionId"
    if sessionId /= testSessionId
        then return Nothing
        else do
            params <- obj .: "params"
            context <- params .: "context"
            contextId <- context .: "id"
            auxData <- context .: "auxData"
            frameId <- auxData .: "frameId"
            case testFrameId of
                Just fId -> if fId == frameId then return (Just (contextId, frameId)) else return Nothing
                Nothing -> return $ Just (contextId, frameId)

{- Returns Just (executionContextId, frameId), when a Runtime.executionContextCreated message is detected -}
executionContextCreatedMessage :: String -> Maybe String -> ByteString -> Maybe (Int, String)
executionContextCreatedMessage testSessionId frameId message = do
    result <- AE.decode message :: Maybe Object
    join $ parseMaybe (getContextAndFrameIdFromContextCreationMessage testSessionId frameId) result

executionContextCreatedMessageOnStart :: Int -> String -> ByteString -> [(Int, String)] -> Either ([(Int, String)], WebsocketResult) [(Int, String)]
executionContextCreatedMessageOnStart messageToWaitFor sessionId message prevData = do
    case AE.decode message :: Maybe Object of
        Just result ->
            case join $ parseMaybe (getContextAndFrameIdFromContextCreationMessage sessionId Nothing) result of
                Just messageData -> Right $ messageData : prevData
                Nothing -> case parseMaybe decodeWebsocketResult result of
                    Just resultData -> if mId resultData == messageToWaitFor then Left (prevData, resultData) else Right prevData
                    Nothing -> Right prevData
        Nothing -> Right prevData

messageResponse :: Int -> ByteString -> Maybe WebsocketResult
messageResponse requestId message = do
    let result = AE.decode message :: Maybe WebsocketResult
    case result of
        Just x -> if mId x == requestId then Just x else Nothing
        Nothing -> Nothing

messageResponses :: [(Int, Int, String)] -> ByteString -> Maybe (Int, Int, String, WebsocketResult)
messageResponses messagesToExpect message = do
    result <- AE.decode message :: Maybe WebsocketResult
    isResultToMessage result messagesToExpect
  where
    isResultToMessage :: WebsocketResult -> [(Int, Int, String)] -> Maybe (Int, Int, String, WebsocketResult)
    isResultToMessage message ((expectedId, executionContextId, frameId) : remainding) =
        if mId message == expectedId
            then Just (expectedId, executionContextId, frameId, message)
            else isResultToMessage message remainding
    isResultToMessage _ _ = Nothing
