module Network.QMux.Types.Exception where

import Control.Exception qualified as E

import Network.QMux.Imports
import Network.QMux.Types.Error
import Network.QMux.Types.Frame

-- | User level exceptions for QUIC.
data QUICException
    = ConnectionIsClosed ReasonPhrase
    | TransportErrorIsReceived TransportError ReasonPhrase
    | TransportErrorIsSent TransportError ReasonPhrase
    | ApplicationProtocolErrorIsReceived ApplicationProtocolError ReasonPhrase
    | ApplicationProtocolErrorIsSent ApplicationProtocolError ReasonPhrase
    | ConnectionIsTimeout String
    | ConnectionIsReset
    | StreamIsClosed
    | -- | Early data the server rejected and which could not be re-sent:
      --   under lower limits, the streams opened are reset
      --   (draft-ietf-quic-qmux Sec 8.2); under another protocol, the
      --   connection is ended.
      EarlyDataIsRejected
    | VersionIsUnknown Word32
    | NoVersionIsSpecified
    | VersionNegotiationFailed
    | BadThingHappen E.SomeException
    deriving (Show)

instance E.Exception QUICException
