{-# LANGUAGE RecordWildCards #-}

module Network.QMux.Stream.Queue where

import Control.Concurrent.STM
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)

import Network.QMux.Session.Types (
    connectionEndedSTM,
    waitFinishedSTM,
 )
import Network.QMux.Stream.Types

putRecvStreamQ :: Stream -> ByteString -> IO ()
putRecvStreamQ Stream{..} = atomically . writeTQueue (recvStreamQ streamRecvQ)

takeRecvStreamQ :: Stream -> IO ByteString
takeRecvStreamQ s@Stream{..} = atomically $ do
    checkStaleSTM s
    readTQueue (recvStreamQ streamRecvQ) `orElse` waitFinishedSTM streamSession

-- | Waiting until 'Network.QUIC.recvStream' would not block: something
--   is pending from a read before, the end of the stream has been read,
--   something is in the queue (data, a FIN or a reset), or the connection
--   has ended.
--
--   @since 0.3.25
waitReadableSTM :: Stream -> STM ()
waitReadableSTM s@Stream{..} = do
    stale <- isStaleSTM s
    eos <- readTVar $ endOfStream streamRecvQ
    pending <- readTVar $ pendingData streamRecvQ
    unless (stale || eos || isJust pending) $
        void (peekTQueue $ recvStreamQ streamRecvQ)
            `orElse` connectionEndedSTM streamSession

tryTakeRecvStreamQ :: Stream -> IO (Maybe ByteString)
tryTakeRecvStreamQ Stream{..} = atomically $ tryReadTQueue $ recvStreamQ streamRecvQ
