{-# LANGUAGE OverloadedStrings #-}

module RunSpec where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as E
import Control.Monad (forever, void)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as Short
import Network.Socket (SockAddr (..))
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux.ByteStream
import Network.QMux.IO
import Network.QMux.Parameters
import Network.QMux.Record
import Network.QMux.Run
import Network.QMux.Session.Types (Limits (..), Session, sendControl)
import Network.QMux.Stream (Stream, streamId)
import Network.QMux.Types
import Network.QMux.Types.Role

-- | Running a client and a server over a pair in memory, answering what
--   the client's application returns.
pair :: Config -> (Session -> IO a) -> (Session -> IO ()) -> IO a
pair conf client server = do
    (bsC, bsS) <- newByteStreamPair
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- E.try $ runSession Server conf bsS server
        putMVar done (r :: Either E.SomeException ())
    x <- runSession Client conf bsC client
    _ <- timeout 3000000 $ takeMVar done
    return x

-- | Everything until the FIN.
recvAll :: Stream -> IO BS.ByteString
recvAll s = go []
  where
    go acc = do
        bs <- recvStream s 16384
        if BS.null bs then return $ BS.concat $ reverse acc else go (bs : acc)

echo :: Session -> IO ()
echo sess = do
    s <- acceptStream sess
    dat <- recvAll s
    sendStream s dat
    closeStream s

within :: IO a -> IO a
within io = timeout 10000000 io >>= maybe (E.throwIO $ userError "timed out") return

spec :: Spec
spec = describe "runSession" $ do
    it "carries a stream both ways" $ within $ do
        r <-
            pair
                defaultConfig
                ( \sess -> do
                    s <- stream sess
                    sendStream s "hello"
                    shutdownStream s
                    recvAll s
                )
                echo
        r `shouldBe` "hello"
    it "carries more than the windows hold" $ within $ do
        let dat = BS.replicate 3000000 0x61
        r <-
            pair
                defaultConfig
                ( \sess -> do
                    s <- stream sess
                    sendStream s dat
                    shutdownStream s
                    recvAll s
                )
                echo
        r `shouldBe` dat
    it "carries a unidirectional stream" $
        within $
            do
                got <- newEmptyMVar
                pair
                    defaultConfig
                    ( \sess -> do
                        s <- unidirectionalStream sess
                        sendStream s "one way"
                        closeStream s
                        takeMVar got
                    )
                    $ \sess -> do
                        s <- acceptStream sess
                        recvAll s >>= putMVar got
                `shouldReturn` "one way"
    it "carries DATAGRAMs" $
        within $
            do
                let conf =
                        defaultConfig
                            { confParameters =
                                defaultTransportParameters{tpMaxDatagramFrameSize = 1200}
                            }
                pair
                    conf
                    ( \sess -> do
                        -- An echo first, so that the peer's parameters are in.
                        s <- stream sess
                        sendStream s "x"
                        shutdownStream s
                        _ <- recvAll s
                        sendDatagram sess "dgram"
                        recvDatagram sess
                    )
                    $ \sess -> do
                        echo sess
                        recvDatagram sess >>= sendDatagram sess
                `shouldReturn` "dgram"
    -- A peer may close as soon as it has the FIN, before the writer has
    -- marked it as sent: 'shutdownStream' took it for unsent then.
    it "does not take a FIN being sent for unsent when the peer closes" $ within $ do
        (bsC0, bsS) <- newByteStreamPair
        let bsC =
                bsC0
                    { bsSendWith = \bss giveUp -> do
                        r <- bsSendWith bsC0 bss giveUp
                        threadDelay 100000
                        return r
                    }
        _ <- forkIO $ runSession Server defaultConfig bsS $ \sess ->
            acceptStream sess >>= void . recvAll
        r <- runSession Client defaultConfig bsC $ \sess -> do
            s <- stream sess
            sendStream s "hello"
            E.try $ shutdownStream s
        either (\e -> show (e :: QUICException)) show r `shouldBe` "()"
    it "splits control frames into records of the size allowed" $ within $ do
        r <-
            pair
                defaultConfig
                ( \sess -> do
                    sendControl sess $ replicate 4000 $ MaxData 1073741823
                    s <- stream sess
                    sendStream s "hello"
                    shutdownStream s
                    recvAll s
                )
                echo
        r `shouldBe` "hello"
    it "closes with a reason longer than a record" $ within $ do
        (bsC, bsS) <- newByteStreamPair
        done <- newEmptyMVar
        _ <- forkIO $ do
            r <- E.try $ runSession Server defaultConfig bsS $ \sess ->
                void $ acceptStream sess
            putMVar done r
        r <- E.try $ runSession Client defaultConfig bsC $ \sess -> do
            abortConnection sess (ApplicationProtocolError 9) $
                Short.toShort $
                    BS.replicate 20000 0x61
            threadDelay 3000000
        case r of
            Left (ApplicationProtocolErrorIsSent (ApplicationProtocolError 9) _) -> return ()
            _ -> expectationFailure $ show (r :: Either QUICException ())
        r' <- takeMVar done
        case r' of
            Left (ApplicationProtocolErrorIsReceived (ApplicationProtocolError 9) _) -> return ()
            _ -> expectationFailure $ show (r' :: Either QUICException ())
    it "tells the client the server has closed" $ within $ do
        r <- pair defaultConfig (tryQ . acceptStream) (\_ -> return ())
        case r of
            Left (ConnectionIsClosed _) -> return ()
            _ -> expectationFailure $ "not closed: " ++ show (fmap streamId r)
    it "times out an idle connection" $ within $ do
        let conf =
                defaultConfig
                    { confParameters =
                        defaultTransportParameters{tpMaxIdleTimeout = Milliseconds 300}
                    }
        (bsC, bsS0) <- newByteStreamPair
        -- The server takes what comes 100ms late, so that the client
        -- times out first rather than see the server shut down.
        let bsS = bsS0{bsRecvWith = \g -> threadDelay 100000 >> bsRecvWith bsS0 g}
        _ <- forkIO $ void $ tryQ $ runSession Server conf bsS acceptStream
        r <- tryQ $ runSession Client conf bsC acceptStream
        case r of
            Left (ConnectionIsTimeout _) -> return ()
            _ -> expectationFailure $ "not timed out: " ++ show (fmap streamId r)
    it
        "closes with PROTOCOL_VIOLATION when the first frame is not QX_TRANSPORT_PARAMETERS"
        $ within
        $ do
            (bsC, bsS) <- newByteStreamPair
            _ <- forkIO $ do
                -- The peer: a record of PADDING, then waiting for what comes.
                bss <- encodeRecord defaultMaxRecordSize [QFrame $ Padding 1]
                _ <- bsSendWith bsS bss retry
                return ()
            r <- tryQ $ runSession Client defaultConfig bsC acceptStream
            case r of
                Left (TransportErrorIsSent ProtocolViolation _) -> return ()
                _ -> expectationFailure "no PROTOCOL_VIOLATION"
    describe "keepAlive" $ do
        let conf =
                defaultConfig
                    { confParameters =
                        defaultTransportParameters{tpMaxIdleTimeout = Milliseconds 300}
                    }
        it "keeps an idle connection alive with QX_PING" $ within $ do
            r <-
                pair
                    conf
                    ( \sess -> do
                        keepAlive sess $ threadDelay 1500000
                        s <- stream sess
                        sendStream s "alive"
                        shutdownStream s
                        recvAll s
                    )
                    echo
            r `shouldBe` "alive"
        -- Every record sent resets the idle timer, QX_PING too (draft Sec
        -- 7.1): a peer which is gone is the transport's to notice (#81).
        it "leaves a peer which never answers to the transport" $ within $ do
            r <- withSilentPeer [] $ \bs ->
                timeout 1500000 $
                    tryQ $
                        runSession Client conf bs $ \sess ->
                            keepAlive sess $ acceptStream sess
            case r of
                Nothing -> return ()
                Just _ -> expectationFailure "ended by the idle timer"
    it "closes with PROTOCOL_VIOLATION on a QX_PING response to nothing" $ within $ do
        r <- withSilentPeer [QxPingResponse 1] $ \bs ->
            tryQ $ runSession Client defaultConfig bs acceptStream
        case r of
            Left (TransportErrorIsSent ProtocolViolation _) -> return ()
            _ -> expectationFailure "no PROTOCOL_VIOLATION"

    describe "abortConnection" $ do
        it "ends the connection with the application error on both ends" $ within $ do
            (bsC, bsS) <- newByteStreamPair
            got <- newEmptyMVar
            _ <- forkIO $ do
                r <- tryQ $ runSession Server defaultConfig bsS $ \sess -> do
                    s <- acceptStream sess
                    recvAll s
                putMVar got r
            r <- tryQ $ runSession Client defaultConfig bsC $ \sess -> do
                s <- stream sess
                sendStream s "x"
                abortConnection sess (ApplicationProtocolError 7) "bye"
                -- What waits on the connection gives up.
                _ <- tryQ $ acceptStream sess
                return ()
            case r of
                Left (ApplicationProtocolErrorIsSent (ApplicationProtocolError 7) "bye") ->
                    return ()
                _ -> expectationFailure $ "client: " ++ show r
            rs <- takeMVar got
            case rs of
                Left (ApplicationProtocolErrorIsReceived (ApplicationProtocolError 7) "bye") ->
                    return ()
                _ -> expectationFailure $ "server: " ++ show rs
        it "leaves a connection already over as it is" $ within $ do
            let client sess = do
                    _ <- tryQ $ acceptStream sess
                    abortConnection sess (ApplicationProtocolError 7) "late"
            pair defaultConfig client (\_ -> return ()) `shouldReturn` ()

    describe "an application which waits on nothing in the connection" $ do
        it "is given up on once the peer has closed" $ within $ do
            r <- tryQ $ pair defaultConfig (\_ -> threadDelay 30000000) (\_ -> return ())
            case r of
                Left (ConnectionIsClosed _) -> return ()
                _ -> expectationFailure $ "not closed: " ++ show r
        it "is given up on at the idle timeout" $ within $ do
            let conf =
                    defaultConfig
                        { confParameters =
                            defaultTransportParameters{tpMaxIdleTimeout = Milliseconds 300}
                        }
            r <- withSilentPeer [] $ \bs ->
                tryQ $ runSession Client conf bs $ \_ -> threadDelay 30000000
            case r of
                Left (ConnectionIsTimeout _) -> return ()
                _ -> expectationFailure $ "not timed out: " ++ show r

    it "tells the addresses and the probe timeout, and pings" $ within $ do
        r <-
            pair
                defaultConfig
                ( \sess -> do
                    ping sess
                    addrs <- getSockAddrs sess
                    pto <- probeTimeout sess
                    -- Still up after the answer to the QX_PING.
                    s <- stream sess
                    sendStream s "x"
                    shutdownStream s
                    x <- recvAll s
                    return (addrs, pto, x)
                )
                echo
        r `shouldBe` ((SockAddrUnix "", SockAddrUnix ""), Microseconds 1000000, "x")
    it "closes a normal end with the code set, taken as normal" $ within $ do
        (bsC, bsS) <- newByteStreamPair
        got <- newEmptyMVar
        let h3NoError = ApplicationProtocolError 0x100
        _ <- forkIO $ do
            r <- tryQ $ runSession Server defaultConfig bsS $ \sess -> do
                setNormalClose sess h3NoError
                acceptStream sess
            putMVar got r
        runSession Client defaultConfig bsC $ \sess -> setNormalClose sess h3NoError
        r <- takeMVar got
        case r of
            Left (ConnectionIsClosed _) -> return ()
            _ -> expectationFailure $ "not a normal end: " ++ show (fmap streamId r)
    describe "0-RTT with the parameters remembered" $ do
        it "sends before the peer's parameters arrive" $ within $ do
            (bsC, bsS0) <- newByteStreamPair
            gate <- newTVarIO False
            got <- newEmptyMVar
            -- The server sends nothing, its parameters neither, until it
            -- has what the client sent.
            let bsS =
                    bsS0
                        { bsSendWith = \bss g -> do
                            w <- atomically $ (Right <$> (readTVar gate >>= check)) `orElse` (Left <$> g)
                            either (return . Left) (\_ -> bsSendWith bsS0 bss g) w
                        }
                conf =
                    defaultConfig
                        { confRemembered = Just defaultTransportParameters
                        , confOnPeerParameters = putMVar got
                        }
            _ <- forkIO $ runSession Server defaultConfig bsS $ \sess -> do
                s <- acceptStream sess
                dat <- recvAll s
                atomically $ writeTVar gate True
                sendStream s dat
                closeStream s
            r <- runSession Client conf bsC $ \sess -> do
                s <- stream sess
                sendStream s "early"
                shutdownStream s
                recvAll s
            r `shouldBe` "early"
            takeMVar got `shouldReturn` defaultTransportParameters
        it "writes records of the size remembered" $ within $ do
            (bsC, bsS) <- newByteStreamPair
            let tp = defaultTransportParameters{tpMaxRecordSize = 65536}
                conf = defaultConfig{confRemembered = Just tp}
            -- The peer says nothing: the client is in 0-RTT throughout.
            _ <- forkIO $ void $ tryQ $ runSession Client conf bsC $ \sess -> do
                s <- stream sess
                sendStream s $ BS.replicate 40000 0x61
                threadDelay 10000000
            let largest buf = case parseRecord 65536 buf of
                    Right (Parsed frames rest)
                        | BS.length frames > defaultMaxRecordSize -> return $ BS.length frames
                        | otherwise -> largest rest
                    _ -> do
                        bs <- either (const "") id <$> bsRecvWith bsS retry
                        largest (buf <> bs)
            siz <- largest ""
            siz `shouldSatisfy` (<= 65536)
        it "closes with PROTOCOL_VIOLATION when the peer lowers them" $ within $ do
            let tp = defaultTransportParameters
                low = tp{tpLimits = (tpLimits tp){limMaxData = 1000}}
                cconf = defaultConfig{confRemembered = Just tp}
                sconf = defaultConfig{confParameters = low}
            (bsC, bsS) <- newByteStreamPair
            _ <- forkIO $ void $ tryQ $ runSession Server sconf bsS acceptStream
            r <- tryQ $ runSession Client cconf bsC acceptStream
            case r of
                Left (TransportErrorIsSent ProtocolViolation _) -> return ()
                _ -> expectationFailure $ "no PROTOCOL_VIOLATION: " ++ show (fmap streamId r)

-- | A peer which sends its transport parameters and the frames given,
--   and then nothing, not even answers.
withSilentPeer :: [QFrame] -> (ByteStream -> IO a) -> IO a
withSilentPeer frames body = do
    (bsC, bsS) <- newByteStreamPair
    let tp = encodeTransportParameters defaultTransportParameters
    bss <- encodeRecord defaultMaxRecordSize $ QxTransportParameters tp : frames
    _ <- bsSendWith bsS bss retry
    -- Taking what comes, so that the sender never waits for room.
    _ <- forkIO $ forever $ bsRecvWith bsS retry
    body bsC

-- | 'E.try' at 'QUICException'.
tryQ :: IO a -> IO (Either QUICException a)
tryQ = E.try
