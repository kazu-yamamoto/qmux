module Network.QMux.Session.Types where

import Control.Concurrent.STM (STM)

data Session

class HasSession c

instance HasSession Session

waitFinishedSTM :: HasSession c => c -> STM a
connectionEndedSTM :: HasSession c => c -> STM ()
currentEpochSTM :: Session -> STM Int
waitFinSettledSTM :: Session -> STM ()
