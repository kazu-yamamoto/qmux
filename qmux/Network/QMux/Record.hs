{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | QMux Records (draft-ietf-quic-qmux-02 Sec 3.2) and the frames QMux
--   adds to those of QUIC (Sec 4.2 and 4.3).
module Network.QMux.Record (
    QFrame (..),
    qxTransportParametersType,
    qxPingType,
    qxPingResponseType,
    defaultMaxRecordSize,
    encodeRecord,
    Parsed (..),
    parseRecord,
    decodeRecordFrames,
) where

import qualified Control.Exception as E
import qualified Data.ByteString as BS

import Network.QMux.Frame
import Network.QMux.Imports
import Network.QMux.Types

-- | A frame of QMux: one of QUIC's, or one of its own.
data QFrame
    = QFrame Frame
    | -- | Encoded as in RFC 9000 Sec 18
      QxTransportParameters ByteString
    | QxPing Int64
    | QxPingResponse Int64
    deriving (Eq, Show)

qxTransportParametersType, qxPingType, qxPingResponseType :: FrameType
qxTransportParametersType = 0x3f5153300d0a0d0a
qxPingType = 0x348c67529ef8c7bd
qxPingResponseType = 0x348c67529ef8c7be

-- | The largest Frames field of a record when max_record_size is not
--   given: a 2-octet Size and this make a full TLS record.
defaultMaxRecordSize :: Int
defaultMaxRecordSize = 16382

----------------------------------------------------------------

-- | A record holding the frames, as its Size and its Frames, the frames
--   taking at most the given octets.
encodeRecord :: Int -> [QFrame] -> IO [ByteString]
encodeRecord siz qframes = do
    frames <- withWriteBuffer siz $ \wbuf -> mapM_ (encodeQFrame wbuf) qframes
    return [encodeInt $ fromIntegral $ BS.length frames, frames]

encodeQFrame :: WriteBuffer -> QFrame -> IO ()
encodeQFrame wbuf (QFrame frame) = encodeFrame wbuf frame
encodeQFrame wbuf (QxTransportParameters params) = do
    encodeInt' wbuf qxTransportParametersType
    encodeInt' wbuf $ fromIntegral $ BS.length params
    copyByteString wbuf params
encodeQFrame wbuf (QxPing n) = do
    encodeInt' wbuf qxPingType
    encodeInt' wbuf n
encodeQFrame wbuf (QxPingResponse n) = do
    encodeInt' wbuf qxPingResponseType
    encodeInt' wbuf n

----------------------------------------------------------------

-- | What is at the front of the octets received.
data Parsed
    = -- | Not all of a record yet
      Incomplete
    | -- | The Frames field of a record, and what follows it
      Parsed ByteString ByteString
    deriving (Eq, Show)

-- | Taking a record off the front of the octets received, its Frames
--   field taking at most the given octets (our max_record_size).
parseRecord :: Int -> ByteString -> Either (TransportError, ReasonPhrase) Parsed
parseRecord maxSiz bs =
    if BS.null bs || BS.length bs < n
        then Right Incomplete
        else
            let siz = decodeInt $ BS.take n bs
                rest = BS.drop n bs
             in if
                    -- Sec 3.2: "one or more QUIC frames".
                    | siz == 0 -> Left (FrameEncodingError, "an empty record")
                    -- Sec 5.2.
                    | siz > fromIntegral maxSiz ->
                        Left (FrameEncodingError, "a record over max_record_size")
                    | fromIntegral (BS.length rest) < siz -> Right Incomplete
                    | otherwise ->
                        let (frames, rest') = BS.splitAt (fromIntegral siz) rest
                         in Right $ Parsed frames rest'
  where
    n
        | BS.null bs = 0
        | otherwise = 1 `shiftL` fromIntegral (BS.head bs `shiftR` 6)

-- | The frames of a record's Frames field.  A frame that omits its length
--   takes the rest of the record (Sec 4.1).
decodeRecordFrames
    :: ByteString -> IO (Either (TransportError, ReasonPhrase) [QFrame])
decodeRecordFrames bs = withReadBuffer bs $ \rbuf ->
    loop rbuf id `E.catch` \BufferOverrun ->
        -- Sec 3.2: the end not on a frame boundary.
        return $ Left (FrameEncodingError, "a frame cut short")
  where
    loop rbuf build = do
        left <- remainingSize rbuf
        if left <= 0
            then return $ Right $ build []
            else do
                ftyp <- fromIntegral <$> decodeInt' rbuf
                r <- decodeQFrame rbuf ftyp
                case r of
                    Left e -> return $ Left e
                    Right qframe -> loop rbuf (build . (qframe :))

decodeQFrame
    :: ReadBuffer -> FrameType -> IO (Either (TransportError, ReasonPhrase) QFrame)
decodeQFrame rbuf ftyp
    | ftyp == qxTransportParametersType = do
        len <- decodeLength rbuf
        Right . QxTransportParameters <$> extractByteString rbuf len
    | ftyp == qxPingType = Right . QxPing <$> decodeInt' rbuf
    | ftyp == qxPingResponseType = Right . QxPingResponse <$> decodeInt' rbuf
    | otherwise = do
        frame <- decodeFrameBody rbuf ftyp
        return $
            if permitted frame
                then Right $ QFrame frame
                -- Sec 4: a prohibited frame, and RFC 9000 Sec 12.4: an
                -- unknown one.
                else Left (FrameEncodingError, "a frame QMux does not carry")

-- | The QUIC frames QMux carries (Sec 4 and 9.1).
permitted :: Frame -> Bool
permitted Padding{} = True
permitted ResetStream{} = True
permitted StopSending{} = True
permitted StreamF{} = True
permitted MaxData{} = True
permitted MaxStreamData{} = True
permitted MaxStreams{} = True
permitted DataBlocked{} = True
permitted StreamDataBlocked{} = True
permitted StreamsBlocked{} = True
permitted ConnectionClose{} = True
permitted ConnectionCloseApp{} = True
permitted Datagram{} = True
permitted _ = False
