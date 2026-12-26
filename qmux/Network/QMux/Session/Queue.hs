-- | The queues between the stream layer and the application, and the
--   transport.
module Network.QMux.Session.Queue where

import Control.Concurrent.STM
import Control.Monad (void, when)

import Network.QMux.Session.Types
import Network.QMux.Stream

takeInput :: HasSession c => c -> IO Input
takeInput = atomically . takeInputSTM

takeInputSTM :: HasSession c => c -> STM Input
takeInputSTM conn = readTQueue (inputQ $ toSession conn) `orElse` waitFinishedSTM conn

-- | Waiting until 'Network.QUIC.acceptStream' would not block: a stream
--   the peer opened is waiting, or the connection has ended.
--
--   @since 0.3.25
waitAcceptableSTM :: HasSession c => c -> STM ()
waitAcceptableSTM conn =
    void (peekTQueue $ inputQ $ toSession conn) `orElse` connectionEndedSTM conn

putInput :: HasSession c => c -> Input -> IO ()
putInput conn inp = atomically $ writeTQueue (inputQ $ toSession conn) inp

takeSendStreamQ :: HasSession c => c -> IO TxStreamData
takeSendStreamQ = atomically . takeSendStreamQSTM

takeSendStreamQSTM :: HasSession c => c -> STM TxStreamData
takeSendStreamQSTM conn = do
    x <- readTQueue $ sendStreamQ $ toSession conn
    addSendStreamQBytes conn $ negate $ queuedLength x
    return x

tryPeekSendStreamQ :: HasSession c => c -> IO (Maybe TxStreamData)
tryPeekSendStreamQ conn = atomically $ tryPeekTQueue $ sendStreamQ $ toSession conn

-- | Putting back, in place of what was taken, the part of it that did
--   not fit: it stays ahead of what the stream queued after it.
replaceSendStreamQ :: HasSession c => c -> TxStreamData -> IO ()
replaceSendStreamQ conn rest = atomically $ do
    let q = sendStreamQ $ toSession conn
    x <- readTQueue q
    unGetTQueue q rest
    addSendStreamQBytes conn $ queuedLength rest - queuedLength x

putSendStreamQSTM :: HasSession c => c -> TxStreamData -> STM ()
putSendStreamQSTM conn x = do
    writeTQueue (sendStreamQ $ toSession conn) x
    addSendStreamQBytes conn $ queuedLength x

putSendStreamQ :: HasSession c => c -> TxStreamData -> IO ()
putSendStreamQ conn = atomically . putSendStreamQSTM conn

queuedLength :: TxStreamData -> Int
queuedLength (TxStreamData _ _ _ len _) = len

addSendStreamQBytes :: HasSession c => c -> Int -> STM ()
addSendStreamQBytes conn diff = when (diff /= 0) $ do
    n <- (+ diff) <$> readTVar bytes
    writeTVar bytes n
    full <- readTVar isFull
    let full'
            | full = n > maxSendStreamQBytes `div` 2
            | otherwise = n >= maxSendStreamQBytes
    when (full' /= full) $ writeTVar isFull full'
  where
    bytes = sendStreamQBytes $ toSession conn
    isFull = sendStreamQFull $ toSession conn

-- | Waiting until more stream data may be queued.
waitSendStreamQSTM :: HasSession c => c -> STM ()
waitSendStreamQSTM conn = readTVar (sendStreamQFull $ toSession conn) >>= check . not

isEmptyStreamSTM :: HasSession c => c -> STM Bool
isEmptyStreamSTM conn = isEmptyTQueue $ sendStreamQ $ toSession conn
