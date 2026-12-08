-- | What a client keeps from a connection to resume the next one, with
--   0-RTT (draft-ietf-quic-qmux-02 Sec 8.2) if the server allows it.
module Network.QMux.TLS.Resumption (
    ResumptionInfo (..),
    defaultResumptionInfo,
    isResumptionPossible,
    is0RTTPossible,
    encodeResumptionInfo,
    decodeResumptionInfo,
) where

import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (isJust)
import Network.QMux
import qualified Network.TLS as TLS

-- | What a client keeps from a connection to resume the next one.
data ResumptionInfo = ResumptionInfo
    { resumptionSession :: Maybe (TLS.SessionID, TLS.SessionData)
    -- ^ The latest ticket from the server
    , resumptionParameters :: Maybe TransportParameters
    -- ^ The server's transport parameters, to send 0-RTT under
    }
    deriving (Eq, Show)

-- | Nothing to resume.
defaultResumptionInfo :: ResumptionInfo
defaultResumptionInfo = ResumptionInfo Nothing Nothing

-- | Whether there is a ticket to resume with.
isResumptionPossible :: ResumptionInfo -> Bool
isResumptionPossible = isJust . resumptionSession

-- | Whether the server allows early data with the ticket, and its
--   parameters are known.
is0RTTPossible :: ResumptionInfo -> Bool
is0RTTPossible ri = case resumptionSession ri of
    Just (_, sd) ->
        TLS.sessionMaxEarlyDataSize sd > 0 && isJust (resumptionParameters ri)
    Nothing -> False

-- | Encoding t'ResumptionInfo', e.g. to store it.  A session tls cannot
--   encode is left out.
encodeResumptionInfo :: ResumptionInfo -> BS.ByteString
encodeResumptionInfo ri =
    LBS.toStrict $
        B.toLazyByteString $
            B.word8 1
                <> opt
                    ( do
                        (sid, sd) <- resumptionSession ri
                        bs <- TLS.encodeSessionData sd
                        return $ field sid <> field bs
                    )
                <> opt (field . encodeTransportParameters <$> resumptionParameters ri)
  where
    opt :: Maybe Builder -> Builder
    opt = maybe (B.word8 0) (B.word8 1 <>)
    field bs = B.word32BE (fromIntegral $ BS.length bs) <> B.byteString bs

-- | Taking back what 'encodeResumptionInfo' made.
decodeResumptionInfo :: BS.ByteString -> Maybe ResumptionInfo
decodeResumptionInfo bs0 = do
    (1, bs1) <- BS.uncons bs0
    (msess, bs2) <- opt bs1 $ \bs -> do
        (sid, bs') <- field bs
        (enc, bs'') <- field bs'
        sd <- TLS.decodeSessionData enc
        return ((sid, sd), bs'')
    (mtp, bs3) <- opt bs2 $ \bs -> do
        (enc, bs') <- field bs
        tp <- either (const Nothing) Just $ decodeTransportParameters enc
        return (tp, bs')
    if BS.null bs3 then Just (ResumptionInfo msess mtp) else Nothing
  where
    opt bs p = case BS.uncons bs of
        Just (0, bs') -> Just (Nothing, bs')
        Just (1, bs') -> do
            (x, bs'') <- p bs'
            return (Just x, bs'')
        _ -> Nothing
    field bs
        | BS.length bs < 4 = Nothing
        | otherwise =
            let (lenBs, rest) = BS.splitAt 4 bs
                len = BS.foldl' (\n w -> n * 256 + fromIntegral w) 0 lenBs
             in if BS.length rest < len then Nothing else Just (BS.splitAt len rest)
