{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- | The stream layer of a connection, which QUIC and QMux share.
module Network.QMux.Session.Types where

import Control.Concurrent.STM
import Control.Exception qualified as E
import Network.Control (
    RxFlow,
    TxFlow,
    newRxFlow,
    newTxFlow,
 )

import Network.QMux.DatagramQ
import Network.QMux.Imports
import Network.QMux.Stream.Table
import Network.QMux.Stream.Types
import Network.QMux.Types
import Network.QMux.Types.Int64Map (Int64Map)
import Network.QMux.Types.Int64Map qualified as IntMap
import Network.QMux.Types.Int64Set (Int64Set)
import Network.QMux.Types.Int64Set qualified as IntSet
import Network.QMux.Types.Role
import Network.Socket (SockAddr)

newtype StreamIdBase = StreamIdBase {fromStreamIdBase :: Int64}
    deriving (Eq, Show)

data Concurrency = Concurrency
    { currentStream :: StreamId
    , maxStreams :: StreamIdBase
    , closedStreams :: Int64
    -- ^ For the peer's streams: how many of them we are done with
    , targetStreams :: Int64
    -- ^ For the peer's streams: how many may be open at once (#86)
    }
    deriving (Show)

newConcurrency :: Role -> Direction -> Int64 -> Concurrency
newConcurrency rl dir n = Concurrency{..}
  where
    bidi = dir == Bidirectional
    currentStream
        | rl == Client = if bidi then 0 else 2
        | otherwise = if bidi then 1 else 3
    maxStreams = StreamIdBase n
    closedStreams = 0
    targetStreams = n

-- | The peer-initiated streams of one type that have been opened so far.
--
-- Every id below 'openedNext' has been opened, save those in
-- 'openedSkipped': the peer used a higher-numbered stream first, which opens
-- these too (RFC 9000 Sec 3.2), but nothing has arrived for them yet.  A
-- stream that has been opened and is no longer in the stream table has been
-- closed, and a frame for it -- typically a retransmission that crossed our
-- acknowledgement -- must not open it again.
data OpenedStreams = OpenedStreams
    { openedNext :: StreamId
    , openedSkipped :: Int64Set
    }
    deriving (Show)

newOpenedStreams :: Concurrency -> OpenedStreams
newOpenedStreams conc = OpenedStreams (currentStream conc) IntSet.empty

-- | What the stream layer asks of the transport under it.
data Transport = Transport
    { tSendControl :: [Frame] -> IO ()
    -- ^ Sending frames of the stream layer, such as MAX_DATA or
    --   RESET_STREAM.  The transport picks the packet they go in.
    , tSendDatagram :: ByteString -> IO ()
    -- ^ Sending a DATAGRAM frame, or throwing why it cannot go.
    , tIsClosed :: IO Bool
    -- ^ Whether the transport has closed, sending nothing more.
    , tKeepAlive :: forall a. IO a -> IO a
    -- ^ Keeping the connection from idling out while the action runs.
    , tAbort :: ApplicationProtocolError -> ReasonPhrase -> IO ()
    -- ^ Asking for the connection to end with this application error.
    , tPing :: IO ()
    -- ^ Sending a frame the peer answers: QX_PING, or PING in QUIC.
    , tSetNormalClose :: ApplicationProtocolError -> IO ()
    -- ^ Closing a normal end with this code instead of NO_ERROR, as
    --   HTTP/3 does (RFC 9114 Sec 5.2); the peer's is a normal end too.
    , tSockAddrs :: IO (SockAddr, SockAddr)
    -- ^ Our address and the peer's.
    , tProbeTimeout :: IO Microseconds
    -- ^ How long to wait for an answer: the PTO in QUIC.
    }

-- | The transport parameters the stream layer goes by (RFC 9000 Sec 18.2):
--   what QUIC and QMux both exchange.
data Limits = Limits
    { limMaxData :: Int64
    , limMaxStreamDataBidiLocal :: Int64
    , limMaxStreamDataBidiRemote :: Int64
    , limMaxStreamDataUni :: Int64
    , limMaxStreamsBidi :: Int64
    , limMaxStreamsUni :: Int64
    }
    deriving (Eq, Show)

-- | What the peer allows before it has said.
zeroLimits :: Limits
zeroLimits = Limits 0 0 0 0 0 0

-- | Hooks of the stream layer, for testing.
data StreamHooks = StreamHooks
    { shResetReceived :: Stream -> ApplicationProtocolError -> IO ()
    , shResetReceived2 :: Maybe Stream -> ApplicationProtocolError -> Int64 -> IO ()
    }

{- FOURMOLU_DISABLE -}
-- | The stream layer of a connection, which QUIC and QMux share: the
--   streams, their flow control and the queues to and from them.
data Session = Session
    { sessionRole       :: Role
    , sessionTransport  :: Transport
    , sessionHooks      :: StreamHooks
    , sessionMyLimits   :: Limits
    , peerLimits        :: IORef Limits
    , inputQ            :: InputQ
    , sendStreamQ       :: SendStreamQ
    , sendStreamQBytes  :: TVar Int
    -- ^ The octets in 'sendStreamQ'
    , sendStreamQFull   :: TVar Bool
    -- ^ From 'maxSendStreamQBytes' on, until half of it has been taken.
    --   Apart from the count, so that what waits for it is not woken by
    --   every packet.
    , recvDatagramQ     :: DatagramQ
    , streamTable       :: TVar StreamTable
    , -- | What a stream the application has closed still owes the
      -- connection's window, for as long as the peer has not finished it.
      -- See 'Network.QUIC.Connection.StreamTable.departStream'.
      departedStreams   :: TVar (Int64Map Departed)
    , -- | What all the streams hold out of order, as 'reassCost' charges it.
      reassCostTotal    :: IORef Int
    , myStreamId        :: TVar Concurrency -- C:0 S:1
    , myUniStreamId     :: TVar Concurrency -- C:2 S:3
    , peerStreamId      :: IORef Concurrency -- C:1 S:0
    , peerUniStreamId   :: IORef Concurrency -- C:3 S:2
    , peerOpened        :: IORef OpenedStreams -- C:1 S:0
    , peerUniOpened     :: IORef OpenedStreams -- C:3 S:2
    , flowTx            :: TVar TxFlow
    , flowRx            :: IORef RxFlow
    , peerLimitsReset   :: TVar Int
    -- ^ How many times 'Network.QUIC.Connection.StreamTable.resetTxStreamLimits'
    --   has run, for a stream being added to tell it missed one.
    , sessionEnd        :: TVar (Maybe E.SomeException)
    -- ^ Why the connection ended, however it did: what a wait on the
    --   connection throws.  The first reason recorded stays.
    , sessionEndCause   :: TVar (Maybe E.SomeException)
    -- ^ What 'sessionEnd' was made of, as thrown.
    , sessionEpoch      :: TVar Int
    -- ^ Moved on when rejected 0-RTT resets the streams: a stream made
    --   before is stale.
    , sessionFinSending :: TVar Bool
    -- ^ Whether the transport is sending a FIN it has not marked as sent yet
    }

newSession :: Role -> Limits -> DatagramQ -> Transport -> StreamHooks -> IO Session
newSession sessionRole sessionMyLimits recvDatagramQ sessionTransport sessionHooks = do
    peerLimits        <- newIORef zeroLimits
    inputQ            <- newTQueueIO
    sendStreamQ       <- newTQueueIO
    sendStreamQBytes  <- newTVarIO 0
    sendStreamQFull   <- newTVarIO False
    streamTable       <- newTVarIO emptyStreamTable
    departedStreams   <- newTVarIO IntMap.empty
    reassCostTotal    <- newIORef 0
    myStreamId        <- newTVarIO (newConcurrency sessionRole Bidirectional 0)
    myUniStreamId     <- newTVarIO (newConcurrency sessionRole Unidirectional 0)
    peerStreamId      <- newIORef peerConcurrency
    peerUniStreamId   <- newIORef peerUniConcurrency
    peerOpened        <- newIORef (newOpenedStreams peerConcurrency)
    peerUniOpened     <- newIORef (newOpenedStreams peerUniConcurrency)
    flowTx            <- newTVarIO (newTxFlow 0) -- limit is set in Handshake
    flowRx            <- newIORef (newRxFlow $ limMaxData sessionMyLimits)
    peerLimitsReset   <- newTVarIO 0
    sessionEnd        <- newTVarIO Nothing
    sessionEndCause   <- newTVarIO Nothing
    sessionEpoch      <- newTVarIO 0
    sessionFinSending <- newTVarIO False
    return Session{..}
  where
    peer
        | sessionRole == Client = Server
        | otherwise = Client
    peerConcurrency = newConcurrency peer Bidirectional (limMaxStreamsBidi sessionMyLimits)
    peerUniConcurrency = newConcurrency peer Unidirectional (limMaxStreamsUni sessionMyLimits)
{- FOURMOLU_ENABLE -}

-- | What has a stream layer: a connection of any transport, or the
--   layer itself.
class HasSession c where
    toSession :: c -> Session

instance HasSession Session where
    toSession = id

-- | Whether this end is the client.
sessionIsClient :: HasSession c => c -> Bool
sessionIsClient c = sessionRole (toSession c) == Client

sessionIsServer :: HasSession c => c -> Bool
sessionIsServer c = sessionRole (toSession c) == Server

newtype Input = InpStream Stream deriving (Show)

type InputQ = TQueue Input

type SendStreamQ = TQueue TxStreamData

-- | How many octets of stream data a connection queues before
--   'Network.QMux.sendStream' waits for the transport to take some.
--
-- The peer's flow control windows do not bound it: they are as large as the
-- peer likes, and it can open them wide and then take nothing.
maxSendStreamQBytes :: Int
maxSendStreamQBytes = 1048576

-- | What the connection's end was made of, as thrown, if it has ended; an
--   asynchronous exception wrapped in 'BadThingHappen'.
connectionEndCause :: HasSession c => c -> IO (Maybe E.SomeException)
connectionEndCause conn = readTVarIO $ sessionEndCause $ toSession conn

isConnectionEnded :: HasSession c => c -> IO Bool
isConnectionEnded conn = isJust <$> readTVarIO (sessionEnd $ toSession conn)

-- | Waiting until the connection has finished, however it did, and then
--   throwing why: what 'Network.QUIC.acceptStream', 'Network.QUIC.recvStream'
--   and the like throw once it has.  It never returns, so it can be
--   composed with a wait of the caller's own to give up on that wait.
--
--   @since 0.3.25
waitFinishedSTM :: HasSession c => c -> STM a
waitFinishedSTM conn = readTVar (sessionEnd $ toSession conn) >>= maybe retry throwSTM

-- | Waiting for the transport to mark the FINs it is sending.
waitFinSettledSTM :: Session -> STM ()
waitFinSettledSTM sess = readTVar (sessionFinSending sess) >>= check . not

-- | Which reset of the streams the session is at.
currentEpochSTM :: Session -> STM Int
currentEpochSTM = readTVar . sessionEpoch

-- | Waiting for the connection to end, without throwing.
connectionEndedSTM :: HasSession c => c -> STM ()
connectionEndedSTM conn = readTVar (sessionEnd $ toSession conn) >>= check . isJust

-- | Throwing why the connection ended, if it has.
checkConnectionEndSTM :: HasSession c => c -> STM ()
checkConnectionEndSTM conn = waitFinishedSTM conn `orElse` return ()

-- | Sending frames of the stream layer through its transport.
sendControl :: HasSession c => c -> [Frame] -> IO ()
sendControl c = tSendControl $ sessionTransport $ toSession c

-- | Whether the transport has closed, sending nothing more.
transportClosed :: HasSession c => c -> IO Bool
transportClosed c = tIsClosed $ sessionTransport $ toSession c

-- | Closing a connection with/without a transport error.
--   Internal threads should use this.
closeConnection :: HasSession c => c -> TransportError -> ReasonPhrase -> IO ()
closeConnection _conn err desc = E.throwIO quicexc
  where
    quicexc = TransportErrorIsSent err desc
