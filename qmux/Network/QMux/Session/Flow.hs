{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- | The connection's flow control (RFC 9000 Sec 4).
module Network.QMux.Session.Flow where

import Control.Concurrent.STM
import Network.Control

import Network.QMux.Imports
import Network.QMux.Session.Types

readConnectionFlowTx :: HasSession c => c -> STM TxFlow
readConnectionFlowTx (toSession -> Session{..}) = readTVar flowTx

addTxData :: HasSession c => c -> Int -> STM ()
addTxData (toSession -> Session{..}) n = modifyTVar' flowTx add
  where
    add flow = flow{txfSent = txfSent flow + fromIntegral n}

setTxMaxData :: HasSession c => c -> Int64 -> IO ()
setTxMaxData (toSession -> Session{..}) n = atomically $ modifyTVar' flowTx set
  where
    set flow
        | txfLimit flow < n = flow{txfLimit = n}
        | otherwise = flow

-- | 'setTxMaxData' that may lower: only for 0-RTT rejected.
resetTxMaxData :: HasSession c => c -> Int64 -> IO ()
resetTxMaxData (toSession -> Session{..}) n =
    atomically $ modifyTVar' flowTx $ \flow -> flow{txfLimit = n}

getRxMaxData :: HasSession c => c -> IO Int64
getRxMaxData (toSession -> Session{..}) = rxfLimit <$> readIORef flowRx

updateFlowRx :: HasSession c => c -> Int64 -> IO (Maybe Int64)
updateFlowRx (toSession -> Session{..}) consumed =
    atomicModifyIORef' flowRx $ maybeOpenRxWindow consumed FCTMaxData

checkRxMaxData :: HasSession c => c -> Int64 -> IO Bool
checkRxMaxData (toSession -> Session{..}) len =
    atomicModifyIORef' flowRx $ checkRxLimit len
