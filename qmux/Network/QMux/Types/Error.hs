{-# LANGUAGE PatternSynonyms #-}

module Network.QMux.Types.Error where

import Data.Int (Int64)
import Data.Word (Word8)
import Text.Printf

-- | Transport errors of QUIC.
newtype TransportError = TransportError Int64 deriving (Eq)

{- FOURMOLU_DISABLE -}
pattern NoError                 :: TransportError
pattern NoError                  = TransportError  0x0

pattern InternalError           :: TransportError
pattern InternalError            = TransportError  0x1

pattern ConnectionRefused       :: TransportError
pattern ConnectionRefused        = TransportError  0x2

pattern FlowControlError        :: TransportError
pattern FlowControlError         = TransportError  0x3

pattern StreamLimitError        :: TransportError
pattern StreamLimitError         = TransportError  0x4

pattern StreamStateError        :: TransportError
pattern StreamStateError         = TransportError  0x5

pattern FinalSizeError          :: TransportError
pattern FinalSizeError           = TransportError  0x6

pattern FrameEncodingError      :: TransportError
pattern FrameEncodingError       = TransportError  0x7

pattern TransportParameterError :: TransportError
pattern TransportParameterError  = TransportError  0x8

pattern ConnectionIdLimitError  :: TransportError
pattern ConnectionIdLimitError   = TransportError  0x9

pattern ProtocolViolation       :: TransportError
pattern ProtocolViolation        = TransportError  0xa

pattern InvalidToken            :: TransportError
pattern InvalidToken             = TransportError  0xb

pattern ApplicationError        :: TransportError
pattern ApplicationError         = TransportError  0xc

pattern CryptoBufferExceeded    :: TransportError
pattern CryptoBufferExceeded     = TransportError  0xd

pattern KeyUpdateError          :: TransportError
pattern KeyUpdateError           = TransportError  0xe

pattern AeadLimitReached        :: TransportError
pattern AeadLimitReached         = TransportError  0xf

pattern NoViablePath            :: TransportError
pattern NoViablePath             = TransportError 0x10

pattern VersionNegotiationError :: TransportError
pattern VersionNegotiationError  = TransportError 0x11

instance Show TransportError where
    show (TransportError    0x0) = "NoError"
    show (TransportError    0x1) = "InternalError"
    show (TransportError    0x2) = "ConnectionRefused"
    show (TransportError    0x3) = "FlowControlError"
    show (TransportError    0x4) = "StreamLimitError"
    show (TransportError    0x5) = "StreamStateError"
    show (TransportError    0x6) = "FinalSizeError"
    show (TransportError    0x7) = "FrameEncodingError"
    show (TransportError    0x8) = "TransportParameterError"
    show (TransportError    0x9) = "ConnectionIdLimitError"
    show (TransportError    0xa) = "ProtocolViolation"
    show (TransportError    0xb) = "InvalidToken"
    show (TransportError    0xc) = "ApplicationError"
    show (TransportError    0xd) = "CryptoBufferExceeded"
    show (TransportError    0xe) = "KeyUpdateError"
    show (TransportError    0xf) = "AeadLimitReached"
    show (TransportError   0x10) = "NoViablePath"
    show (TransportError   0x11) = "VersionNegotiationError"
    show (TransportError      x)
      | 0x100 <= x && x <= 0x01ff = "TLS" ++ alertName (fromIntegral (x - 0x100))
      | otherwise = "TransportError " ++ printf "%x" x
{- FOURMOLU_ENABLE -}

-- | Converting a TLS alert to a corresponding transport error.
{- FOURMOLU_DISABLE -}
-- | The name of a TLS alert (RFC 8446 Sec 6), as tls shows it: what a
--   CRYPTO_ERROR carries in QUIC (RFC 9001 Sec 4.8).
alertName :: Word8 -> String
alertName   0 = "CloseNotify"
alertName  10 = "UnexpectedMessage"
alertName  20 = "BadRecordMac"
alertName  21 = "DecryptionFailed"
alertName  22 = "RecordOverflow"
alertName  30 = "DecompressionFailure"
alertName  40 = "HandshakeFailure"
alertName  42 = "BadCertificate"
alertName  43 = "UnsupportedCertificate"
alertName  44 = "CertificateRevoked"
alertName  45 = "CertificateExpired"
alertName  46 = "CertificateUnknown"
alertName  47 = "IllegalParameter"
alertName  48 = "UnknownCa"
alertName  49 = "AccessDenied"
alertName  50 = "DecodeError"
alertName  51 = "DecryptError"
alertName  60 = "ExportRestriction"
alertName  70 = "ProtocolVersion"
alertName  71 = "InsufficientSecurity"
alertName  80 = "InternalError"
alertName  86 = "InappropriateFallback"
alertName  90 = "UserCanceled"
alertName 100 = "NoRenegotiation"
alertName 109 = "MissingExtension"
alertName 110 = "UnsupportedExtension"
alertName 111 = "CertificateUnobtainable"
alertName 112 = "UnrecognizedName"
alertName 113 = "BadCertificateStatusResponse"
alertName 114 = "BadCertificateHashValue"
alertName 115 = "UnknownPskIdentity"
alertName 116 = "CertificateRequired"
alertName 117 = "GeneralError"
alertName 120 = "NoApplicationProtocol"
alertName 121 = "EchRequired"
alertName   x = "AlertDescription " ++ show x
{- FOURMOLU_ENABLE -}

-- | An error code of the application, as in RESET_STREAM and
--   CONNECTION_CLOSE (RFC 9000 Sec 20.2).
newtype ApplicationProtocolError = ApplicationProtocolError Int64
    deriving (Eq, Show)
