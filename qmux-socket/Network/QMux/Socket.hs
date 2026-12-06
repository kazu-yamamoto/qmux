-- | QMux over sockets: TCP, UNIX domain sockets and socket pairs.
--   "Network.QMux.Socket.Client" and "Network.QMux.Socket.Server" run the
--   connections.
module Network.QMux.Socket (
    Connection,
    localSockAddr,
    remoteSockAddr,
    waitServerStoppingSTM,
    socketByteStream,
    runSocket,
    module Network.QMux,
) where

import Network.QMux
import Network.QMux.Socket.Internal
