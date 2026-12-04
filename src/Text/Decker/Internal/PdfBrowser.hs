-- | The programs a PDF export needs while it runs: a headless Chrome that
-- renders the deck, and an HTTP server that Chrome loads the deck from.
module Text.Decker.Internal.PdfBrowser
  ( chromeHost,
    freePort,
    withHeadlessChrome,
    withPdfServer,
  )
where

import Control.Concurrent
import Control.Concurrent.STM (newTVarIO, readTVarIO)
import Control.Exception
import Control.Lens ((&), (.~), (^.))
import Control.Monad (unless, void)
import Network.Socket qualified as Socket
import Text.Decker.Internal.External (runExternal)
import Text.Decker.Project.ActionContext (ActionContext, Flags (PortFlag), extra, server)
import Text.Decker.Server.Server (aPort, runHttpServer)
import Text.Decker.Server.Types (ServerState (..), boundPort)
import Text.Pandoc (Meta)

chromeHost :: String
chromeHost = "127.0.0.1"

-- | Runs the action with a headless Chrome that accepts remote debugging
-- connections on the port passed to the action. Chrome is stopped when the
-- action ends, also if it fails. Each Chrome gets a free port of its own, so
-- that concurrent exports of other decker processes do not use it.
withHeadlessChrome :: Meta -> (Int -> IO a) -> IO a
withHeadlessChrome meta action = do
  port <- freePort
  withListening "chrome" port (runExternal "chromeheadless" (show port) "" meta) (action port)

-- | Runs the action with a decker HTTP server of this process. The action gets
-- the port of the server. A server that already runs in this process (started
-- by @decker pdf@ or @decker --server@) is used as it is, otherwise one is
-- started on a free port just for the action. A server on the configured port
-- may belong to another decker process that serves another project.
withPdfServer :: ActionContext -> (Int -> IO a) -> IO a
withPdfServer context action = do
  running <- (^. boundPort) <$> readTVarIO (context ^. server)
  case running of
    Just port -> action port
    Nothing -> do
      port <- freePort
      -- A server state of its own keeps the port out of the process' state.
      state <- newTVarIO (ServerState [] mempty Nothing)
      let own =
            context
              & extra .~ (PortFlag port : filter (not . aPort) (context ^. extra))
              & server .~ state
      withListening "server" port (runHttpServer own) (action port)

-- | A TCP port on the loopback interface that is free right now.
freePort :: IO Int
freePort = do
  let hints = Socket.defaultHints {Socket.addrSocketType = Socket.Stream, Socket.addrFlags = [Socket.AI_NUMERICHOST]}
  addrs <- Socket.getAddrInfo (Just hints) (Just chromeHost) (Just "0")
  case addrs of
    [] -> throwIO $ userError $ "PDF export: cannot resolve " <> chromeHost
    addr : _ ->
      bracket (Socket.openSocket addr) Socket.close $ \sock -> do
        Socket.bind sock (Socket.addrAddress addr)
        fromIntegral <$> Socket.socketPort sock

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
      up <- isListening port
      unless up $ do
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
      up <- isListening port
      if
        | not up -> return True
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
