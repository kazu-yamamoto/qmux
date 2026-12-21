{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

-- | The transport parameters of QMux (draft-ietf-quic-qmux-02 Sec 5),
--   carried by QX_TRANSPORT_PARAMETERS and encoded as in RFC 9000 Sec 18.
module Network.QMux.Parameters (
    TransportParameters (..),
    defaultTransportParameters,
    peerDefaultTransportParameters,
    encodeTransportParameters,
    decodeTransportParameters,
    lowers0RTTLimits,
) where

import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.Set qualified as Set
import System.IO.Unsafe (unsafeDupablePerformIO)

import Network.QMux.Imports
import Network.QMux.Record (defaultMaxRecordSize)
import Network.QMux.Session.Types (Limits (..))
import Network.QMux.Types

-- | What QX_TRANSPORT_PARAMETERS carries (draft-ietf-quic-qmux-02 Sec 5):
--   the ones of RFC 9000 that QMux keeps, and max_record_size.
data TransportParameters = TransportParameters
    { tpMaxIdleTimeout :: Milliseconds
    -- ^ 0 for none
    , tpLimits :: Limits
    , tpMaxRecordSize :: Int
    -- ^ The largest Frames field of a record to receive
    , tpMaxDatagramFrameSize :: Int
    -- ^ 0 for no DATAGRAM frames (RFC 9221)
    }
    deriving (Eq, Show)

-- | What we send unless told otherwise: the defaults of quic.
defaultTransportParameters :: TransportParameters
defaultTransportParameters =
    TransportParameters
        { tpMaxIdleTimeout = Milliseconds 30000
        , tpLimits =
            Limits
                { limMaxData = 1048576
                , limMaxStreamDataBidiLocal = 262144
                , limMaxStreamDataBidiRemote = 262144
                , limMaxStreamDataUni = 262144
                , limMaxStreamsBidi = 64
                , limMaxStreamsUni = 10
                }
        , tpMaxRecordSize = defaultMaxRecordSize
        , tpMaxDatagramFrameSize = 0
        }

-- | What a parameter the peer leaves out means (RFC 9000 Sec 18.2 and
--   draft-ietf-quic-qmux-02 Sec 5.2).
peerDefaultTransportParameters :: TransportParameters
peerDefaultTransportParameters =
    TransportParameters
        { tpMaxIdleTimeout = Milliseconds 0
        , tpLimits = Limits 0 0 0 0 0 0
        , tpMaxRecordSize = defaultMaxRecordSize
        , tpMaxDatagramFrameSize = 0
        }

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
pattern MaxIdleTimeout, InitialMaxData, InitialMaxStreamDataBidiLocal,
    InitialMaxStreamDataBidiRemote, InitialMaxStreamDataUni,
    InitialMaxStreamsBidi, InitialMaxStreamsUni, MaxDatagramFrameSize,
    MaxRecordSize :: Int64
pattern MaxIdleTimeout                 = 0x01
pattern InitialMaxData                 = 0x04
pattern InitialMaxStreamDataBidiLocal  = 0x05
pattern InitialMaxStreamDataBidiRemote = 0x06
pattern InitialMaxStreamDataUni        = 0x07
pattern InitialMaxStreamsBidi          = 0x08
pattern InitialMaxStreamsUni           = 0x09
pattern MaxDatagramFrameSize           = 0x20
pattern MaxRecordSize                  = 0x0571c59429cd0845
{- FOURMOLU_ENABLE -}

-- | Sec 5.1: what QUIC uses and QMux has no place for.  0x00, 0x02, 0x03
--   and 0x0a to 0x10.
prohibited :: Int64 -> Bool
prohibited k = k `elem` [0x00, 0x02, 0x03] || (0x0a <= k && k <= 0x10)

----------------------------------------------------------------

-- | The body of QX_TRANSPORT_PARAMETERS, which
--   'decodeTransportParameters' takes back.
encodeTransportParameters :: TransportParameters -> ByteString
encodeTransportParameters tp =
    BS.concat
        [ BS.concat [encodeInt k, encodeInt $ fromIntegral $ BS.length v, v]
        | (k, v) <- kvs
        ]
  where
    Limits{..} = tpLimits tp
    Milliseconds idle = tpMaxIdleTimeout tp
    int k n = (k, encodeInt n)
    kvs =
        [ int MaxIdleTimeout idle
        , int InitialMaxData limMaxData
        , int InitialMaxStreamDataBidiLocal limMaxStreamDataBidiLocal
        , int InitialMaxStreamDataBidiRemote limMaxStreamDataBidiRemote
        , int InitialMaxStreamDataUni limMaxStreamDataUni
        , int InitialMaxStreamsBidi limMaxStreamsBidi
        , int InitialMaxStreamsUni limMaxStreamsUni
        ]
            ++ [ int MaxRecordSize $ fromIntegral $ tpMaxRecordSize tp
               | tpMaxRecordSize tp /= defaultMaxRecordSize
               ]
            ++ [ int MaxDatagramFrameSize $ fromIntegral $ tpMaxDatagramFrameSize tp
               | tpMaxDatagramFrameSize tp > 0
               ]

-- | The peer's transport parameters, or why they are refused with
--   TRANSPORT_PARAMETER_ERROR.  Ones we do not know are ignored (RFC 9000
--   Sec 7.4.2).
decodeTransportParameters
    :: ByteString -> Either ReasonPhrase TransportParameters
decodeTransportParameters bs = do
    kvs <- maybe (Left "a transport parameter cut short") Right $ decodeList bs
    let keys = map fst kvs
    when (Set.size (Set.fromList keys) /= length keys) $
        Left "a transport parameter given twice"
    when (any prohibited keys) $
        Left "a transport parameter QMux prohibits"
    foldM update peerDefaultTransportParameters kvs
  where
    update tp (k, v) = case k of
        MaxIdleTimeout -> (\n -> tp{tpMaxIdleTimeout = Milliseconds n}) <$> int v
        InitialMaxData -> lim v $ \n l -> l{limMaxData = n}
        InitialMaxStreamDataBidiLocal -> lim v $ \n l -> l{limMaxStreamDataBidiLocal = n}
        InitialMaxStreamDataBidiRemote -> lim v $ \n l -> l{limMaxStreamDataBidiRemote = n}
        InitialMaxStreamDataUni -> lim v $ \n l -> l{limMaxStreamDataUni = n}
        InitialMaxStreamsBidi -> streams v $ \n l -> l{limMaxStreamsBidi = n}
        InitialMaxStreamsUni -> streams v $ \n l -> l{limMaxStreamsUni = n}
        MaxRecordSize -> do
            n <- int v
            -- Sec 5.2: not below the default.
            when (n < fromIntegral defaultMaxRecordSize) $
                Left "max_record_size below the default"
            return
                tp{tpMaxRecordSize = fromIntegral $ min n $ fromIntegral (maxBound :: Int)}
        MaxDatagramFrameSize -> do
            n <- int v
            return
                tp
                    { tpMaxDatagramFrameSize = fromIntegral $ min n $ fromIntegral (maxBound :: Int)
                    }
        _ -> return tp
      where
        lim val f = do
            n <- int val
            return tp{tpLimits = f n $ tpLimits tp}
        -- RFC 9000 Sec 18.2: no more than 2^60 streams.
        streams val f = do
            n <- int val
            when (n > 2 ^ (60 :: Int)) $ Left "too many streams"
            return tp{tpLimits = f n $ tpLimits tp}
    -- A variable-length integer filling the value.
    int v
        | BS.null v = Left "an empty transport parameter"
        | BS.length v /= 1 `shiftL` fromIntegral (BS.head v `shiftR` 6) =
            Left "a transport parameter of the wrong length"
        | otherwise = Right $ decodeInt v

-- | A key, a length and that many octets, repeated until the octets run
--   out, or 'Nothing' if one stops in the middle.
decodeList :: ByteString -> Maybe [(Int64, ByteString)]
decodeList bs =
    unsafeDupablePerformIO $
        E.handle (\BufferOverrun -> return Nothing) $
            withReadBuffer bs (`go` id)
  where
    go rbuf build = do
        left <- remainingSize rbuf
        if left == 0
            then return $ Just $ build []
            else do
                key <- decodeInt' rbuf
                len <- decodeLength rbuf
                val <- extractByteString rbuf len
                go rbuf (build . ((key, val) :))

-- | Whether the parameters are below those remembered for 0-RTT
--   (RFC 9000 Sec 7.4.1, RFC 9221 Sec 3).  max_record_size is remembered
--   too, as max_udp_payload_size is in QUIC (quicwg/qmux#75).
lowers0RTTLimits :: TransportParameters -> TransportParameters -> Bool
lowers0RTTLimits old new =
    or [f (tpLimits new) < f (tpLimits old) | f <- limits]
        || tpMaxDatagramFrameSize new < tpMaxDatagramFrameSize old
        || tpMaxRecordSize new < tpMaxRecordSize old
  where
    limits =
        [ limMaxData
        , limMaxStreamDataBidiLocal
        , limMaxStreamDataBidiRemote
        , limMaxStreamDataUni
        , limMaxStreamsBidi
        , limMaxStreamsUni
        ]
