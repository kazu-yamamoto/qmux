-- | The queues between the stream layer and the application, and the
--   transport.
module Network.QMux.Session.Queue where

import Control.Concurrent.STM
import Control.Monad (void)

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
takeSendStreamQ conn = atomically $ readTQueue $ sendStreamQ $ toSession conn

takeSendStreamQSTM :: HasSession c => c -> STM TxStreamData
takeSendStreamQSTM conn = readTQueue $ sendStreamQ $ toSession conn

tryPeekSendStreamQ :: HasSession c => c -> IO (Maybe TxStreamData)
tryPeekSendStreamQ conn = atomically $ tryPeekTQueue $ sendStreamQ $ toSession conn

-- | Putting back, in place of what was taken, the part of it that did
--   not fit: it stays ahead of what the stream queued after it.
replaceSendStreamQ :: HasSession c => c -> TxStreamData -> IO ()
replaceSendStreamQ conn rest = atomically $ do
    let q = sendStreamQ $ toSession conn
    _ <- readTQueue q
    unGetTQueue q rest

putSendStreamQSTM :: HasSession c => c -> TxStreamData -> STM ()
putSendStreamQSTM conn = writeTQueue (sendStreamQ $ toSession conn)

putSendStreamQ :: HasSession c => c -> TxStreamData -> IO ()
putSendStreamQ conn out = atomically $ writeTQueue (sendStreamQ $ toSession conn) out

isEmptyStreamSTM :: HasSession c => c -> STM Bool
isEmptyStreamSTM conn = isEmptyTQueue $ sendStreamQ $ toSession conn
