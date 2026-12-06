module Network.QMux.Types.Exception where

import qualified Control.Exception as E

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
    | VersionIsUnknown Word32
    | NoVersionIsSpecified
    | VersionNegotiationFailed
    | BadThingHappen E.SomeException
    deriving (Show)

instance E.Exception QUICException
