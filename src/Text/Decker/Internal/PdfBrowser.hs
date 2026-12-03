-- | The programs a PDF export needs while it runs: a headless Chrome that
-- renders the deck, and an HTTP server that Chrome loads the deck from.
module Text.Decker.Internal.PdfBrowser
  ( chromeHost,
    chromePort,
    withHeadlessChrome,
    withPdfServer,
  )
where

import Control.Concurrent
import Control.Exception
import Control.Monad (unless, void)
import Network.Socket qualified as Socket
import Text.Decker.Internal.External (runExternal)
import Text.Decker.Project.ActionContext (ActionContext)
import Text.Decker.Server.Server (runHttpServer)
import Text.Pandoc (Meta)

chromeHost :: String
chromeHost = "127.0.0.1"

chromePort :: Int
chromePort = 9222

-- | Runs the action with a headless Chrome that accepts remote debugging
-- connections on 'chromePort'. Chrome is stopped when the action ends, also if
-- it fails.
withHeadlessChrome :: Meta -> IO a -> IO a
withHeadlessChrome meta =
  withListening "chrome" chromePort $
    runExternal "chromeheadless" (show chromePort) "" meta

-- | Runs the action with the decker HTTP server listening on the port. A
-- server that already listens there (started by @decker pdf@ or @decker
-- --server@) is used as it is, otherwise one is started just for the action.
withPdfServer :: ActionContext -> Int -> IO a -> IO a
withPdfServer context port action = do
  running <- isListening port
  if running
    then action
    else withListening "server" port (runHttpServer context) action

-- | Runs the service in a thread, waits until it listens on the port, runs the
-- action and then kills the thread. Killing a thread that runs an external
-- program terminates the program, but the program may still hold the port for
-- a moment. The release therefore waits until the port is closed, so that the
-- next export does not talk to a service that is about to vanish.
withListening :: String -> Int -> IO () -> IO a -> IO a
withListening name port service action = do
  free <- waitUntilClosed port
  unless free $ failListening name port "is already in use by another program"
  exited <- newEmptyMVar
  bracket
    (forkIOWithUnmask $ \unmask -> try (unmask service) >>= putMVar exited)
    (\thread -> killThread thread >> readMVar exited >> void (waitUntilClosed port))
    (const $ waitForPort name port exited >> action)

-- | Waits up to 30 seconds for the port to accept connections. Fails early if
-- the service exits before that.
waitForPort :: String -> Int -> MVar (Either SomeException ()) -> IO ()
waitForPort name port exited = loop (300 :: Int)
  where
    loop tries = do
      listening <- isListening port
      unless listening $ do
        status <- tryReadMVar exited
        case status of
          Just (Left e) -> failWith $ "failed to start: " <> show e
          Just (Right ()) -> failWith "exited right after the start"
          Nothing
            | tries <= 0 -> failWith "does not listen after 30 seconds"
            | otherwise -> threadDelay 100000 >> loop (tries - 1)
    failWith = failListening name port

-- | Waits up to 10 seconds for the port to stop accepting connections. Returns
-- whether it did.
waitUntilClosed :: Int -> IO Bool
waitUntilClosed port = loop (100 :: Int)
  where
    loop tries = do
      listening <- isListening port
      if
        | not listening -> return True
        | tries <= 0 -> return False
        | otherwise -> threadDelay 100000 >> loop (tries - 1)

failListening :: String -> Int -> String -> IO a
failListening name port msg =
  throwIO $ userError $ "PDF export: " <> name <> " on port " <> show port <> " " <> msg

-- | Whether something accepts TCP connections on the loopback port.
isListening :: Int -> IO Bool
isListening port = do
  let hints = Socket.defaultHints {Socket.addrSocketType = Socket.Stream}
  addrs <- Socket.getAddrInfo (Just hints) (Just chromeHost) (Just (show port))
  case addrs of
    [] -> return False
    addr : _ -> do
      result <-
        try @IOException $
          bracket (Socket.openSocket addr) Socket.close $ \sock ->
            Socket.connect sock (Socket.addrAddress addr)
      return $ either (const False) (const True) result
