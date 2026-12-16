{-# LANGUAGE ScopedTypeVariables #-}

module Network.QMux.Socket.Internal (
    Connection (..),
    waitServerStoppingSTM,
    socketByteStream,
    sessionOn,
    runSocket,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Network.QMux
import Network.QMux.Socket.Run (setUserTimeout)
import Network.Socket
import qualified Network.Socket.ByteString as NSB

-- | A QMux connection over a socket.
data Connection = Connection
    { connSession :: Session
    , localSockAddr :: SockAddr
    -- ^ Our address
    , remoteSockAddr :: SockAddr
    -- ^ The peer's address
    , connServerStopping :: STM ()
    }

instance HasSession Connection where
    toSession = connSession

-- | Returning once the server this connection belongs to is told to stop,
--   to finish what it is doing.  Never returns for a client.
waitServerStoppingSTM :: Connection -> STM ()
waitServerStoppingSTM = connServerStopping

-- | A connected stream socket as the byte stream under QMux: TCP, a UNIX
--   domain socket or one of a socket pair.
socketByteStream :: Socket -> IO ByteStream
socketByteStream s = do
    local <- getSocketName s
    remote <- getPeerName s
    return $ socketByteStream' s local remote

socketByteStream' :: Socket -> SockAddr -> SockAddr -> ByteStream
socketByteStream' s local remote =
    ByteStream
        { bsRecvWith = NSB.recvWith s 16384
        , bsSendWith = NSB.sendManyWith s
        , bsShutdownWith = \_ ->
            shutdown s ShutdownSend `E.catch` \(_ :: E.IOException) -> return ()
        , bsClose = close s
        , bsSockAddrs = (local, remote)
        }

-- | Running QMux over a connected socket, which it closes when done.
sessionOn
    :: Role -> Config -> STM () -> Socket -> (Connection -> IO a) -> IO a
sessionOn role conf stopping s body = do
    setUserTimeout conf s
    local <- getSocketName s `E.onException` close s
    remote <- getPeerName s `E.onException` close s
    runSession role conf (socketByteStream' s local remote) $ \sess ->
        body $ Connection sess local remote stopping

-- | Running QMux over a connected socket as the given end, closing the
--   socket when done.  For a socket pair, say.
runSocket :: Role -> Config -> Socket -> (Connection -> IO a) -> IO a
runSocket role conf = sessionOn role conf retry
