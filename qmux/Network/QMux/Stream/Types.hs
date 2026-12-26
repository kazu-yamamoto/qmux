{-# LANGUAGE RecordWildCards #-}

module Network.QMux.Stream.Types (
    Stream (..),
    newStream,
    TxStreamData (..),
    StreamState (..),
    RxBounds (..),
    emptyRxBounds,
    Departed (..),
    RecvStreamQ (..),
    RxStreamData (..),
    Reass (..),
    emptyReass,
    Frag (..),
    Length,
    syncFinTx,
    waitFinTx,
    waitFinTxSTM,
    isStaleSTM,
    checkStaleSTM,
) where

import Control.Concurrent.STM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq)
import Network.Control

import Network.QMux.Imports
import {-# SOURCE #-} Network.QMux.Session.Types (
    Session,
    currentEpochSTM,
    waitFinSettledSTM,
    waitFinishedSTM,
 )
import Network.QMux.Types

----------------------------------------------------------------

-- | An abstract data type for streams.
data Stream = Stream
    { streamId :: StreamId
    -- ^ Getting stream identifier.
    , streamSession :: Session
    -- ^ The stream layer the stream belongs to
    , -- "counter" is equivalent to "offset".
      -- It is duplicated but used for API level flow control.
      streamFlowTx :: TVar TxFlow -- counter, maxDax
    , streamFlowRx :: IORef RxFlow -- counter, maxDax
    , streamStateTx :: IORef StreamState -- offset, fin
    , streamStateRx :: IORef StreamState -- offset, fin
    , streamRecvQ :: RecvStreamQ -- input bytestring
    , streamReass :: IORef Reass
    -- ^ Fragments which cannot be delivered yet
    , streamSyncFinTx :: TMVar ()
    , streamResetTx :: TVar TxReset
    -- ^ Whether our sending part has been reset
    , streamResetRx :: IORef (Maybe ApplicationProtocolError)
    -- ^ The error code of a RESET_STREAM from the peer
    , streamReleased :: IORef Bool
    -- ^ Whether we are done with it and have counted it so
    , streamRxBounds :: TVar RxBounds
    -- ^ What has been seen of the stream's end (RFC 9000 Sec 4.5)
    , streamEpoch :: Int
    -- ^ The session's epoch when the stream was made
    }

-- | What the receiving side has seen of where a stream ends.
data RxBounds = RxBounds
    { rxHighest :: Int64
    -- ^ The largest offset plus length seen for it.  The connection's flow
    --   controller counts this as received (RFC 9000 Sec 4.1), gaps and all.
    , rxFinal :: Maybe Int64
    -- ^ Its final size, once that is known
    , rxCredited :: Int64
    -- ^ Octets counted as consumed on the stream's behalf, over and above
    --   what the application has read
    }
    deriving (Eq, Show)

emptyRxBounds :: RxBounds
emptyRxBounds = RxBounds 0 Nothing 0

-- | What is kept of a stream the application has closed while the peer had
--   not said where it ends.
data Departed = Departed
    { depHighest :: Int64
    -- ^ 'rxHighest' so far
    , depLimit :: Int64
    -- ^ The stream's receive limit, which nothing raises any more
    }
    deriving (Eq, Show)

instance Show Stream where
    show s = show $ streamId s

{- FOURMOLU_DISABLE -}
newStream :: Session -> Int64 -> Int64 -> StreamId -> IO Stream
newStream streamSession streamId txLim rxLim = do
    streamFlowTx    <- newTVarIO $ newTxFlow txLim
    streamFlowRx    <- newIORef  $ newRxFlow rxLim
    streamStateTx   <- newIORef emptyStreamState
    streamStateRx   <- newIORef emptyStreamState
    streamRecvQ     <- newRecvStreamQ
    streamReass     <- newIORef emptyReass
    streamSyncFinTx <- newEmptyTMVarIO
    streamResetTx   <- newTVarIO NotReset
    streamResetRx   <- newIORef Nothing
    streamReleased  <- newIORef False
    streamRxBounds  <- newTVarIO emptyRxBounds
    streamEpoch     <- atomically $ currentEpochSTM streamSession
    return Stream{..}
{- FOURMOLU_ENABLE -}

syncFinTx :: Stream -> IO ()
syncFinTx s = void $ atomically $ tryPutTMVar (streamSyncFinTx s) ()

waitFinTx :: Stream -> IO ()
waitFinTx = atomically . waitFinTxSTM

-- | A peer that has got the FIN may close the connection before the
--   transport has marked it as sent: that is waited for, not to take it for
--   unsent.
waitFinTxSTM :: Stream -> STM ()
waitFinTxSTM s =
    takeTMVar (streamSyncFinTx s)
        `orElse` (waitFinSettledSTM sess >> waitFinishedSTM sess)
        `orElse` (isStaleSTM s >>= check >> throwSTM EarlyDataIsRejected)
  where
    sess = streamSession s

-- | Whether the stream was reset with the others when 0-RTT was rejected.
isStaleSTM :: Stream -> STM Bool
isStaleSTM s = (/= streamEpoch s) <$> currentEpochSTM (streamSession s)

-- | Throwing 'EarlyDataIsRejected' for a stale stream.
checkStaleSTM :: Stream -> STM ()
checkStaleSTM s = do
    stale <- isStaleSTM s
    when stale $ throwSTM EarlyDataIsRejected

----------------------------------------------------------------

type Length = Int

-- | Data queued for a stream, with the offset it was given when queued.
--   The offset used to be taken when it was sent, and an entry lost on the
--   way, by a sender cancelled after taking it, gave its offset to the next.
data TxStreamData = TxStreamData Stream Offset [StreamData] Length Fin

data RxStreamData = RxStreamData
    { rxstrmData :: StreamData
    , rxstrmOff :: Offset
    , rxstrmLen :: Length
    , rxstrmFin :: Fin
    }
    deriving (Eq, Show)

-- | What a stream holds past the point it has delivered in order.
data Reass = Reass
    { reassFrags :: Map Offset Frag
    -- ^ Keyed by where each starts: disjoint, never adjacent, and each
    --   starting past the delivered offset
    , reassFin :: Maybe Offset
    -- ^ Where the stream ends, once a FIN is held but not yet delivered
    , reassBytes :: Int
    -- ^ The octets in 'reassFrags'
    , reassGone :: Bool
    -- ^ The stream is gone, and what it held no longer counted
    }

emptyReass :: Reass
emptyReass = Reass Map.empty Nothing 0 False

-- | Contiguous octets held, from its key in 'reassFrags' to 'fragEnd'.
data Frag = Frag
    { fragEnd :: Offset
    , fragData :: Seq StreamData
    -- ^ Not copied when joined, except where a chunk is small
    }

----------------------------------------------------------------

data StreamState = StreamState
    { streamOffset :: Offset
    , streamFin :: Fin
    }
    deriving (Eq, Show)

emptyStreamState :: StreamState
emptyStreamState =
    StreamState
        { streamOffset = 0
        , streamFin = False
        }

----------------------------------------------------------------

data RecvStreamQ = RecvStreamQ
    { recvStreamQ :: TQueue ByteString
    , pendingData :: TVar (Maybe ByteString)
    , endOfStream :: TVar Bool
    }

newRecvStreamQ :: IO RecvStreamQ
newRecvStreamQ = do
    recvStreamQ <- newTQueueIO
    pendingData <- newTVarIO Nothing
    endOfStream <- newTVarIO False
    return RecvStreamQ{..}
