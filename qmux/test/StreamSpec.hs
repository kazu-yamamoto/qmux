{-# LANGUAGE OverloadedStrings #-}

module StreamSpec where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as E
import Control.Monad
import Data.ByteString qualified as BS
import Data.IORef
import Data.Maybe (isNothing)
import Network.Control (TxFlow (..))
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux.IO
import Network.QMux.Receiver
import Network.QMux.Session
import Network.QMux.Stream
import Network.QMux.Types
import ReassSpec (scratchSession, scratchSessionWith)

spec :: Spec
spec = do
    -- The peer's windows were the only bound, so one that opened them wide
    -- could have us queue all that the application had to send.
    describe "the queue of stream data" $ do
        let maxBytes = maxSendStreamQBytes
            chunk = BS.replicate 65536 0
            chunks = maxBytes `div` BS.length chunk
            wide = do
                sess <- scratchSession
                s <- addStream sess 0
                setTxMaxStreamData s $ 2 ^ (60 :: Int)
                setTxMaxData sess $ 2 ^ (60 :: Int)
                return (sess, s)
            soon s dat = do
                late <- registerDelay 50000
                sendStreamWith s dat $ readTVar late >>= check
            fill s = replicateM_ chunks $ sendStream s chunk
        it "makes a sender wait when full, until half of it is taken" $ do
            (sess, s) <- wide
            fill s
            soon s chunk `shouldReturn` Left ()
            replicateM_ (chunks `div` 2 - 1) $ takeSendStreamQ sess
            soon s chunk `shouldReturn` Left ()
            -- A part of an entry counts too.
            Just (TxStreamData _ off dats len _) <- tryPeekSendStreamQ sess
            let rest = map (BS.drop 100) dats
            replaceSendStreamQ sess $ TxStreamData s (off + 100) rest (len - 100) False
            soon s chunk `shouldReturn` Left ()
            void $ takeSendStreamQ sess
            soon s chunk `shouldReturn` Right ()
        it "takes one large write whole" $ do
            (_, s) <- wide
            soon s (BS.replicate (4 * maxBytes) 0) `shouldReturn` Right ()
        it "lets go of a sender when its stream is reset" $ do
            (_, s) <- wide
            fill s
            waiting (sendStream s chunk) $ \result -> do
                resetStream s $ ApplicationProtocolError 0
                result `shouldReturn` Just "StreamIsClosed"
        it "lets go of a sender when the connection ends" $ do
            (sess, s) <- wide
            fill s
            waiting (sendStream s chunk) $ \result -> do
                endSession sess
                result `shouldReturn` Just "ConnectionIsClosed \"end\""
        it "is empty again once rejected 0-RTT has reset the streams" $ do
            (sess, s) <- wide
            fill s
            resetStreamsForRejected sess $ sessionMyLimits sess
            s' <- addStream sess 0
            setTxMaxStreamData s' $ 2 ^ (60 :: Int)
            setTxMaxData sess $ 2 ^ (60 :: Int)
            soon s' chunk `shouldReturn` Right ()
    -- RFC 9000 Sec 3.1: they may arrive before any other frame for a stream
    -- the peer has opened, and used to be lost then.
    describe "STOP_SENDING and MAX_STREAM_DATA before STREAM" $ do
        let stopSending sid = StopSending sid $ ApplicationProtocolError 7
        it "stops a stream before its data comes" $ do
            sent <- newIORef []
            sess <- scratchSessionWith $ \fs -> modifyIORef' sent (++ fs)
            processStreamFrame sess $ stopSending 0
            readIORef sent `shouldReturn` [ResetStream 0 (ApplicationProtocolError 7) 0]
            processStreamFrame sess $ StreamF 0 0 ["question"] False
            strm <- timeout 1000000 (acceptStream sess) >>= maybe (fail "no stream") return
            recvStream strm 1024 `shouldReturn` "question"
            sendStream strm "answer" `shouldThrow` isStreamClosed
        it "raises the limit of a stream before its data comes" $ do
            sess <- scratchSession
            processStreamFrame sess $ MaxStreamData 0 12345
            mstrm <- findStream sess 0
            case mstrm of
                Nothing -> expectationFailure "no stream"
                Just strm -> do
                    txfLimit <$> atomically (readStreamFlowTx strm) `shouldReturn` 12345
                    streamId <$> acceptStream sess `shouldReturn` 0
        it "opens no stream again which has been closed" $ do
            sess <- scratchSession
            processStreamFrame sess $ stopSending 0
            mstrm <- findStream sess 0
            mapM_ (delStream sess) mstrm
            processStreamFrame sess $ stopSending 0
            isNothing <$> findStream sess 0 `shouldReturn` True
        it "refuses a stream past the limit" $ do
            sess <- scratchSession
            let overLimit (TransportErrorIsSent StreamLimitError _) = True
                overLimit _ = False
            processStreamFrame sess (stopSending 4000) `shouldThrow` overLimit

isStreamClosed :: QUICException -> Bool
isStreamClosed StreamIsClosed = True
isStreamClosed _ = False

endSession :: Session -> IO ()
endSession sess =
    atomically . writeTVar (sessionEnd sess) . Just . E.toException $
        ConnectionIsClosed "end"

-- | Starting an action that is to wait, then giving how to get what it
--   throws at last.
waiting :: IO () -> (IO (Maybe String) -> IO a) -> IO a
waiting action body = do
    var <- newEmptyMVar
    tid <- forkIO $ E.try action >>= putMVar var
    threadDelay 20000
    isEmptyMVar var `shouldReturn` True
    let result = either (\e -> show (e :: QUICException)) (const "done") <$> takeMVar var
    body (timeout 1000000 result) `E.finally` killThread tid
