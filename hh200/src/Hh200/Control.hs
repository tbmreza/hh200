{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The run control channel: a Unix domain socket that receives the words
-- @pause@, @resume@ and @stop@.
--
-- A running load test listens on it ('startControlListener'); the dashboard's
-- @POST \/api\/sig@ and the MCP server's control tools write to it
-- ('controlSocketWriter'). Everyone resolves the path with 'controlSocketPath'.
module Hh200.Control
  ( controlSocketPath
  , controlSocketWriter
  , ControlSignal (..)
  , parseControlSignal
  , startControlListener
    -- * Finding a running dashboard (stubs)
  , DashboardEndpoint (..)
  , advertiseDashboard
  , findDashboard
  ) where

import           Control.Concurrent (forkIO, killThread)
import           Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import           Control.Exception (IOException, SomeException, bracketOnError, finally, try)
import           Control.Monad (forever, unless, void)
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import           Data.Maybe (fromMaybe)
import           Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import           Data.Text.Encoding.Error (lenientDecode)
import           Network.Socket ( accept, bind, close, connect, defaultProtocol, listen, socket
                               , Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream) )
import qualified Network.Socket.ByteString as NBS
import qualified Network.Socket.ByteString.Lazy as NBSL
import           System.Environment (lookupEnv)
import           System.Posix.Files (fileExist, getSymbolicLinkStatus, isSocket, removeLink)
import           System.Timeout (timeout)

-- | Path of the Unix domain socket that receives pause/resume/stop signals.
-- Overridable via @HH200_CONTROL_SOCKET@ so tests can point it at a socket
-- they own.
controlSocketPath :: IO FilePath
controlSocketPath = fromMaybe "/tmp/uds_socket" <$> lookupEnv "HH200_CONTROL_SOCKET"

-- | Send one message to the run listening on @path@. Throws an 'IOException'
-- when nothing is listening.
controlSocketWriter :: FilePath -> BL.ByteString -> IO ()
controlSocketWriter path msg =
    bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
        connect sock (SockAddrUnix path)
        NBSL.sendAll sock msg
        close sock

data ControlSignal = SigPause | SigResume | SigStop
    deriving (Show, Eq)

-- | Recognise a control message, ignoring surrounding whitespace so that
-- @echo stop | nc -U \/tmp\/uds_socket@ works too.
parseControlSignal :: Text -> Maybe ControlSignal
parseControlSignal raw =
    case Text.strip raw of
        "pause"  -> Just SigPause
        "resume" -> Just SigResume
        "stop"   -> Just SigStop
        _        -> Nothing

-- | Listen on @path@ and hand every received message to @handler@.
--
-- A socket file left behind by an earlier run is removed first. If another
-- process is still accepting on @path@, or @path@ is something other than a
-- socket, nothing is touched and the reason comes back as 'Left'.
--
-- Messages are handled in the order their connections arrived, so a pause
-- followed by a resume ends up resumed. A client that keeps its connection open
-- holds up the ones after it for at most 'slowClientMicros'; its own message is
-- still handled whenever it finishes.
--
-- On success the result is the action that stops listening and removes the
-- socket file; call it when the run ends.
startControlListener :: FilePath -> (Text -> IO ()) -> IO (Either Text (IO ()))
startControlListener path handler = do
    cleared <- clearStaleSocket path
    case cleared of
        Left why -> pure (Left why)
        Right () -> do
            r <- try (bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
                    bind sock (SockAddrUnix path)
                    listen sock 8
                    pure sock)
            case r of
                Left (e :: IOException) -> pure (Left (Text.pack (show e)))
                Right sock -> do
                    tid <- forkIO (acceptLoop sock)
                    pure (Right (stop tid sock))
  where
    acceptLoop sock = forever $ do
        (client, _) <- accept sock
        done <- newEmptyMVar
        void $ forkIO $ readAll client C8.empty `finally` close client `finally` putMVar done ()
        void $ timeout slowClientMicros (readMVar done)

    -- One message per connection: read to EOF, then dispatch.
    readAll client acc = do
        chunk <- NBS.recv client 4096
        if C8.null chunk
            then unless (C8.null acc) (handler (TE.decodeUtf8With lenientDecode acc))
            else readAll client (acc <> chunk)

    stop tid sock = do
        killThread tid
        close sock
        void (try (removeLink path) :: IO (Either IOException ()))

-- | How long the listener waits for one client before it serves the next. Real
-- clients send a word and close at once.
slowClientMicros :: Int
slowClientMicros = 1000000

-- | Make @path@ free to bind: remove a dead socket file, refuse to touch a
-- live one or a non-socket. (network's 'bind' already retries over a dead
-- socket file; checking first lets us refuse a regular file at that path and
-- say which case we hit.)
clearStaleSocket :: FilePath -> IO (Either Text ())
clearStaleSocket path = do
    exists <- fileExist path
    if not exists
        then pure (Right ())
        else do
            st <- getSymbolicLinkStatus path
            if not (isSocket st)
                then pure (Left (Text.pack path <> " exists and is not a socket"))
                else do
                    live <- try (controlSocketWriter path BL.empty)
                    case live of
                        Right () -> pure (Left ("another hh200 run is already listening on " <> Text.pack path))
                        Left (_ :: SomeException) -> do
                            r <- try (removeLink path)
                            pure $ case r of
                                Right () -> Right ()
                                Left (e :: IOException) -> Left ("cannot remove stale " <> Text.pack path <> ": " <> Text.pack (show e))

--------------------------------------------------------------------------------
-- Finding a running dashboard
--------------------------------------------------------------------------------

-- | Where a running dashboard answers, and which hh200 it is.
data DashboardEndpoint = DashboardEndpoint
  { endpointPort    :: Int
  , endpointVersion :: Text  -- ^ lets a client notice it is a different binary
  } deriving (Show, Eq)

-- | Make this dashboard findable by other hh200 processes. 'Left' if another
-- live dashboard already is; a dead one's leftovers are replaced. The result
-- withdraws it. Whatever it leaves on disk belongs next to
-- 'controlSocketPath', so that tests get one of their own.
--
-- Stub: not implemented. Pinned by @InterplaySpec@.
advertiseDashboard :: DashboardEndpoint -> IO (Either Text (IO ()))
advertiseDashboard = undefined

-- | The dashboard running on this machine, if one answers. What a dashboard
-- that died left behind is 'Nothing', not an error.
--
-- Stub: not implemented. Pinned by @InterplaySpec@.
findDashboard :: IO (Maybe DashboardEndpoint)
findDashboard = undefined
