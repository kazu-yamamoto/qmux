-- | QMux (draft-ietf-quic-qmux): the streams of QUIC over an ordered,
--   reliable byte stream.  This is the stream API, which quic shares, and
--   'runSession', which runs QMux over a t'ByteStream'.  The packages
--   qmux-socket, qmux-tls and qmux-pipe give the byte streams.
--
--   An echo over a pair of byte streams in memory:
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import Control.Concurrent (forkIO)
-- > import Network.QMux
-- >
-- > main :: IO ()
-- > main = do
-- >     (c, s) <- newByteStreamPair
-- >     _ <- forkIO $ runSession Server defaultConfig s $ \sess -> do
-- >         strm <- acceptStream sess
-- >         recvStream strm 1024 >>= sendStream strm
-- >         closeStream strm
-- >     r <- runSession Client defaultConfig c $ \sess -> do
-- >         strm <- stream sess
-- >         sendStream strm "hello"
-- >         shutdownStream strm
-- >         recvStream strm 1024
-- >     print r
module Network.QMux (
    -- * Running
    runSession,
    Config (..),
    defaultConfig,
    TransportParameters (..),
    defaultTransportParameters,
    encodeTransportParameters,
    decodeTransportParameters,
    lowers0RTTLimits,
    Limits (..),
    Role (..),
    ByteStream (..),
    newByteStreamPair,

    -- * Session
    Session,
    HasSession (..),
    waitFinishedSTM,
    keepAlive,
    abortConnection,
    ping,
    setNormalClose,
    getSockAddrs,
    probeTimeout,
    sessionIsClient,

    -- * Stream
    Stream,
    StreamId,
    streamId,
    streamSession,

    -- ** Category
    isClientInitiatedBidirectional,
    isServerInitiatedBidirectional,
    isClientInitiatedUnidirectional,
    isServerInitiatedUnidirectional,

    -- ** Opening
    stream,
    streamWith,
    unidirectionalStream,
    unidirectionalStreamWith,
    acceptStream,
    acceptStreamWith,
    waitAcceptableSTM,

    -- ** Closing
    closeStream,
    closeStreamWith,
    shutdownStream,
    shutdownStreamWith,
    resetStream,
    stopStream,

    -- ** Limits on the peer's streams
    setMaxBidiStreams,
    setMaxUniStreams,

    -- * IO
    recvStream,
    recvStreamWith,
    waitReadableSTM,
    resetReceived,
    sendStream,
    sendStreamWith,
    sendStreamMany,
    sendStreamManyWith,
    sendDatagram,
    recvDatagram,
    recvDatagramMany,
    recvDatagramSTM,
    recvDatagramWith,

    -- * Exceptions and errors
    QUICException (..),
    TransportError (..),
    ApplicationProtocolError (..),
    Milliseconds (..),
    Microseconds (..),
) where

import Network.QMux.ByteStream
import Network.QMux.IO
import Network.QMux.Parameters
import Network.QMux.Run
import Network.QMux.Session
import Network.QMux.Stream
import Network.QMux.Types
import Network.QMux.Types.Role
