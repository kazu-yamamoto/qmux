-- | QMux over TLS over TCP.  "Network.QMux.TLS.Client" and
--   "Network.QMux.TLS.Server" run the connections.
module Network.QMux.TLS (
    Connection,
    localSockAddr,
    remoteSockAddr,
    alpn,
    getHandshakeMode,
    waitServerStoppingSTM,
    tlsByteStream,
    module Network.QMux,
) where

import Network.QMux
import Network.QMux.TLS.Internal
