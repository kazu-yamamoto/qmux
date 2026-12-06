{-# LANGUAGE OverloadedStrings #-}

module RecordSpec where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Test.Hspec

import Network.QMux.Record
import Network.QMux.Types

-- | The Frames field of a record of the frames.
frameBytes :: [QFrame] -> IO BS.ByteString
frameBytes qframes = (!! 1) <$> encodeRecord defaultMaxRecordSize qframes

-- | A whole record of the frames.
recordBytes :: [QFrame] -> IO BS.ByteString
recordBytes qframes = BS.concat <$> encodeRecord defaultMaxRecordSize qframes

-- | The error code a record's frames are refused with, if they are.
refusedWith :: BS.ByteString -> IO (Maybe TransportError)
refusedWith bs = either (Just . fst) (const Nothing) <$> decodeRecordFrames bs

spec :: Spec
spec = do
    describe "encodeRecord and decodeRecordFrames" $ do
        it "give back the frames of QMux" $ do
            let qframes =
                    [ QxTransportParameters "\x04\x02\x40\x00"
                    , QFrame $ StreamF 4 1000 ["hello"] True
                    , QFrame $ MaxData 123456
                    , QFrame $ ResetStream 8 (ApplicationProtocolError 3) 77
                    , QxPing 5
                    , QxPingResponse 5
                    , QFrame $ Datagram True "dgram"
                    , QFrame $ ConnectionClose NoError 0 "bye"
                    ]
            bs <- frameBytes qframes
            decodeRecordFrames bs `shouldReturn` Right qframes
        it "put QX_TRANSPORT_PARAMETERS's type in 8 octets" $ do
            bs <- frameBytes [QxTransportParameters ""]
            BS.take 8 bs `shouldBe` "\xff\x51\x53\x30\x0d\x0a\x0d\x0a"

    describe "decodeRecordFrames" $ do
        it "gives a STREAM frame without a length the rest of the record" $
            -- type 0x08 (no offset, no length, no FIN), stream 4
            decodeRecordFrames "\x08\x04hello"
                `shouldReturn` Right [QFrame $ StreamF 4 0 ["hello"] False]
        it "refuses the frames QMux prohibits" $ do
            mapM_
                ( \f ->
                    (frameBytes [QFrame f] >>= refusedWith) `shouldReturn` Just FrameEncodingError
                )
                [ Ping
                , CryptoF 0 "x"
                , NewToken "t"
                , RetireConnectionID 1
                , HandshakeDone
                ]
        it "refuses an unknown frame" $
            refusedWith "\x40\x40" `shouldReturn` Just FrameEncodingError
        it "refuses a frame cut short" $ do
            bs <- frameBytes [QFrame $ MaxStreamData 4 100000]
            refusedWith (BS.init bs) `shouldReturn` Just FrameEncodingError

    describe "parseRecord" $ do
        it "waits for the rest of a record" $ do
            bs <- recordBytes [QFrame $ StreamF 0 0 [BS.replicate 300 0x61] False]
            mapM_
                ( \k -> parseRecord defaultMaxRecordSize (BS.take k bs) `shouldBe` Right Incomplete
                )
                [0 .. BS.length bs - 1]
        it "takes a record off the front" $ do
            r1 <- recordBytes [QxPing 1]
            r2 <- recordBytes [QxPing 2]
            f1 <- frameBytes [QxPing 1]
            parseRecord defaultMaxRecordSize (r1 <> r2) `shouldBe` Right (Parsed f1 r2)
        it "refuses a record over max_record_size" $ do
            bs <- recordBytes [QFrame $ StreamF 0 0 [BS.replicate 300 0x61] False]
            either (Just . fst) (const Nothing) (parseRecord 100 bs)
                `shouldBe` Just FrameEncodingError
        it "refuses an empty record" $
            isLeft (parseRecord defaultMaxRecordSize "\x00") `shouldBe` True
