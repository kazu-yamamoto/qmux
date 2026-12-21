{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module TLSSpec where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.IORef
import Network.Socket
import Network.TLS qualified as TLS
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux
import Network.QMux.TLS
import Network.QMux.TLS.Client qualified as C
import Network.QMux.TLS.Server qualified as S

recvAll :: Stream -> IO BS.ByteString
recvAll s = go []
  where
    go acc = do
        bs <- recvStream s 16384
        if BS.null bs then return $ BS.concat $ reverse acc else go (bs : acc)

echo :: Connection -> IO ()
echo conn = do
    s <- acceptStream conn
    recvAll s >>= sendStream s
    closeStream s

-- | 'echo' for every stream, until the client is done.
echoAll :: Connection -> IO ()
echoAll conn = do
    r <- E.try $ echo conn
    case r of
        Left (_ :: E.SomeException) -> return ()
        Right () -> echoAll conn

ask :: Connection -> BS.ByteString -> IO BS.ByteString
ask conn dat = do
    s <- stream conn
    sendStream s dat
    shutdownStream s
    recvAll s

within :: IO a -> IO a
within io = timeout 20000000 io >>= maybe (E.throwIO $ userError "timed out") return

serverConfig :: IO S.ServerConfig
serverConfig = do
    cred <-
        either error id
            <$> TLS.credentialLoadX509 "test/servercert.pem" "test/serverkey.pem"
    return
        S.defaultServerConfig
            { S.scCredentials = TLS.Credentials [cred]
            , S.scALPN = \protos ->
                return $ if "qmux-test" `elem` protos then Just "qmux-test" else Nothing
            }

clientConfig :: PortNumber -> C.ClientConfig
clientConfig port =
    C.defaultClientConfig
        { C.ccPortName = show port
        , C.ccALPN = ["qmux-test"]
        , C.ccValidate = False
        }

-- | A server on a fresh port, stopped when the body is done.
withServer :: (Connection -> IO ()) -> (PortNumber -> IO a) -> IO a
withServer = withServer' id

withServer'
    :: (S.ServerConfig -> S.ServerConfig)
    -> (Connection -> IO ())
    -> (PortNumber -> IO a)
    -> IO a
withServer' modify server body = do
    sc <- modify <$> serverConfig
    lsock <- socket AF_INET Stream defaultProtocol
    setSocketOption lsock ReuseAddr 1
    bind lsock $ SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
    listen lsock 16
    SockAddrInet port _ <- getSocketName lsock
    stop <- newTVarIO False
    done <- newEmptyMVar
    _ <- forkIO $ do
        S.runOn sc{S.scStopGrace = 1000000} (readTVar stop >>= check) lsock server
        putMVar done ()
    x <-
        body port `E.finally` do
            atomically $ writeTVar stop True
            takeMVar done
            close lsock
    return x

spec :: Spec
spec = describe "QMux over TLS" $ do
    it "carries a stream both ways" $ within $ do
        r <- withServer echo $ \port -> C.run (clientConfig port) (`ask` "hello")
        r `shouldBe` "hello"
    it "carries more than the windows hold" $ within $ do
        let dat = BS.replicate 5000000 0x63
        r <- withServer echo $ \port -> C.run (clientConfig port) (`ask` dat)
        r `shouldBe` dat
    it "tells the application protocol" $ within $ do
        r <- withServer echo $ \port -> C.run (clientConfig port) (return . alpn)
        r `shouldBe` "qmux-test"
    it "refuses a client without a protocol the server takes" $ within $ do
        r <- withServer echo $ \port ->
            E.try $ C.run (clientConfig port){C.ccALPN = ["other"]} (\_ -> return ())
        case r of
            Left (_ :: E.SomeException) -> return ()
            Right () -> expectationFailure "connected"
    it "refuses a certificate it cannot validate" $ within $ do
        r <- withServer echo $ \port ->
            E.try $ C.run (clientConfig port){C.ccValidate = True} (\_ -> return ())
        case r of
            Left (_ :: TLS.TLSException) -> return ()
            Right () -> expectationFailure "validated"
    describe "resumption" $ do
        it "resumes with the ticket of an earlier connection" $ within $ do
            (mgr, resumed, _) <- sessionManager
            withServer' (\sc -> sc{S.scSessionManager = mgr}) echo $ \port -> do
                let cc = clientConfig port
                (ri, m1) <- C.run cc $ \conn -> do
                    _ <- ask conn "1"
                    (,) <$> C.getResumptionInfo conn <*> getHandshakeMode conn
                m1 `shouldBe` Just TLS.FullHandshake
                C.isResumptionPossible ri `shouldBe` True
                C.is0RTTPossible ri `shouldBe` False
                r <- C.run cc{C.ccResumption = ri} $ \conn ->
                    (,) <$> ask conn "2" <*> getHandshakeMode conn
                r `shouldBe` ("2", Just TLS.PreSharedKey)
            readIORef resumed `shouldReturn` 1
        it "sends early data when the server takes it" $ within $ do
            (mgr, _, once) <- sessionManager
            let modify sc = sc{S.scSessionManager = mgr, S.scUse0RTT = True}
            withServer' modify echo $ \port -> do
                let cc = (clientConfig port){C.ccUse0RTT = True}
                ri <- C.run cc $ \conn -> ask conn "1" >> C.getResumptionInfo conn
                C.is0RTTPossible ri `shouldBe` True
                -- Through encoding, as a client keeping it would.
                let ri' = C.decodeResumptionInfo $ C.encodeResumptionInfo ri
                ri' `shouldBe` Just ri
                let dat = BS.replicate 100000 0x64
                r <- C.run cc{C.ccResumption = ri} $ \conn -> do
                    a <- ask conn dat
                    m <- getHandshakeMode conn
                    return (a, alpn conn, m)
                r `shouldBe` (dat, "qmux-test", Just TLS.RTT0)
            readIORef once `shouldReturn` 1
        it "re-sends early data the server rejects" $ within $ do
            (mgr, _, _) <- sessionManager
            let modify sc = sc{S.scSessionManager = mgr, S.scUse0RTT = True}
            withServer' modify echoAll $ \port -> do
                let cc = (clientConfig port){C.ccUse0RTT = True}
                ri <- C.run cc $ \conn -> ask conn "1" >> C.getResumptionInfo conn
                let use dat = C.run cc{C.ccResumption = ri} $ askAgain dat
                use "2" `shouldReturn` ("2", False, "after", Just TLS.RTT0)
                -- The ticket again: early data is taken only once.
                mapM_
                    ( \dat ->
                        use dat `shouldReturn` (dat, False, "after", Just TLS.FullHandshake)
                    )
                    ["small", BS.replicate 100000 0x65]
        it "resets the streams when the server rejects and lowers the limits" $ within $ do
            (mgr, _, _) <- sessionManager
            let modify sc = sc{S.scSessionManager = mgr, S.scUse0RTT = True}
                lower sc =
                    let conf = S.scConfig sc
                        tp = confParameters conf
                        lim = (tpLimits tp){limMaxData = 65536}
                     in (modify sc){S.scConfig = conf{confParameters = tp{tpLimits = lim}}}
                cc0 port = (clientConfig port){C.ccUse0RTT = True}
            ri <- withServer' modify echoAll $ \port ->
                C.run (cc0 port) $ \conn -> ask conn "1" >> C.getResumptionInfo conn
            -- The server refuses 0-RTT under limits it has lowered.
            withServer' lower echoAll $ \port -> do
                let dat = BS.replicate 100000 0x66
                C.run (cc0 port){C.ccResumption = ri} (askAgain dat)
                    `shouldReturn` (dat, True, "after", Just TLS.PreSharedKey)
        it "ends the connection when the server picks another protocol" $ within $ do
            (mgr, _, _) <- sessionManager
            let modify sc = sc{S.scSessionManager = mgr, S.scUse0RTT = True}
                other sc =
                    (modify sc)
                        { S.scALPN = \protos ->
                            return $ if "other" `elem` protos then Just "other" else Nothing
                        }
                cc0 port =
                    (clientConfig port){C.ccUse0RTT = True, C.ccALPN = ["qmux-test", "other"]}
            ri <- withServer' modify echoAll $ \port ->
                C.run (cc0 port) $ \conn -> ask conn "1" >> C.getResumptionInfo conn
            withServer' other echoAll $ \port -> do
                r <- E.try $ C.run (cc0 port){C.ccResumption = ri} $ \conn -> ask conn "2"
                case r of
                    Left EarlyDataIsRejected -> return ()
                    _ -> expectationFailure $ show r

-- | Asking, and asking again on the same connection if the early data was
--   rejected, which resets the stream; then asking once more.
askAgain
    :: BS.ByteString
    -> Connection
    -> IO (BS.ByteString, Bool, BS.ByteString, Maybe TLS.HandshakeMode13)
askAgain dat conn = do
    r <- E.try $ ask conn dat
    (a, rejected) <- case r of
        Right a -> return (a, False)
        Left EarlyDataIsRejected -> (,True) <$> ask conn dat
        Left e -> E.throwIO e
    b <- ask conn "after"
    m <- getHandshakeMode conn
    return (a, rejected, b, m)

-- | A session manager in memory, counting resumptions with and without
--   early data.
sessionManager :: IO (TLS.SessionManager, IORef Int, IORef Int)
sessionManager = do
    db <- newIORef []
    resumed <- newIORef (0 :: Int)
    once <- newIORef (0 :: Int)
    let get counter k = do
            mv <- lookup k <$> readIORef db
            case mv of
                Just _ -> modifyIORef' counter (+ 1)
                Nothing -> return ()
            return mv
    return
        ( TLS.noSessionManager
            { TLS.sessionResume = get resumed
            , TLS.sessionResumeOnlyOnce = \k -> do
                mv <- get once k
                modifyIORef' db $ filter ((/= k) . fst)
                return mv
            , TLS.sessionEstablish = \k v -> Nothing <$ modifyIORef' db ((k, v) :)
            , TLS.sessionInvalidate = \k -> modifyIORef' db $ filter ((/= k) . fst)
            }
        , resumed
        , once
        )
