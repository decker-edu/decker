{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Text.Decker.Server.Types where

import Control.Concurrent.STM (TChan, TQueue)
import Control.Lens
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Time
import Network.Wai (pathInfo)
import Relude
import Web.Scotty.Trans

-- | Clients are identified by integer ids. Each client has a queue of
-- server-sent events to be written to its open SSE connection.
type Client = (Int, TQueue Text)

type Error = Text

data ServerState = ServerState
  { _clients :: [Client],
    _observed :: Set.Set FilePath,
    -- | The port the HTTP server of this process listens on, while it does.
    _boundPort :: Maybe Int
  }

makeLenses ''ServerState

data VideoOperation
  = Replace FilePath FilePath
  | Append FilePath FilePath
  deriving (Show)

data ActionMsg
  = ServerExit String
  | FileChanged UTCTime FilePath
  | UploadComplete VideoOperation
  deriving (Show)

data Server = Server
  { channel :: TChan ActionMsg,
    serverState :: TVar ServerState
  }
  deriving (Eq)

type AppScottyM a = ScottyT (ReaderT Server IO) a

type AppActionM a = ActionT (ReaderT Server IO) a

requestPathText :: AppActionM Text
requestPathText = Text.intercalate "/" . pathInfo <$> request

requestPathString :: AppActionM String
requestPathString = toString . Text.intercalate "/" . pathInfo <$> request
