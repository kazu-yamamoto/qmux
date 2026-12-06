{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module SocketSpec where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import qualified Data.ByteString as BS
import Network.Socket
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux.Socket
import qualified Network.QMux.Socket.Client as C
import qualified Network.QMux.Socket.Server as S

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

-- | Opening a stream, sending the data and taking back what comes.
ask :: Connection -> BS.ByteString -> IO BS.ByteString
ask conn dat = do
    s <- stream conn
    sendStream s dat
    shutdownStream s
    recvAll s

within :: IO a -> IO a
within io = timeout 20000000 io >>= maybe (E.throwIO $ userError "timed out") return

-- | A server on a listening socket, stopped when the body is done.
withServer :: Socket -> (Connection -> IO ()) -> IO a -> IO a
withServer lsock server body = do
    stop <- newTVarIO False
    done <- newEmptyMVar
    _ <- forkIO $ do
        S.runOn defaultConfig 1000000 (readTVar stop >>= check) lsock server
        putMVar done ()
    x <- body
    atomically $ writeTVar stop True
    takeMVar done
    return x

tcpListening :: IO (Socket, PortNumber)
tcpListening = do
    s <- socket AF_INET Stream defaultProtocol
    setSocketOption s ReuseAddr 1
    bind s $ SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
    listen s 16
    SockAddrInet port _ <- getSocketName s
    return (s, port)

client :: PortNumber -> C.ClientConfig
client port = C.defaultClientConfig{C.ccPortName = show port}

spec :: Spec
spec = do
    describe "TCP" $ do
        it "carries a stream both ways" $ within $ do
            (lsock, port) <- tcpListening
            r <- withServer lsock echo $ C.run (client port) (`ask` "hello")
            close lsock
            r `shouldBe` "hello"
        it "carries more than the windows hold" $ within $ do
            (lsock, port) <- tcpListening
            let dat = BS.replicate 5000000 0x62
            r <- withServer lsock echo $ C.run (client port) (`ask` dat)
            close lsock
            r `shouldBe` dat
        it "serves connections at once" $ within $ do
            (lsock, port) <- tcpListening
            rs <- withServer lsock echo $ do
                vars <- forM [1 .. 10 :: Int] $ \i -> do
                    var <- newEmptyMVar
                    _ <-
                        forkIO $
                            C.run (client port) (`ask` BS.replicate 1000 (fromIntegral i)) >>= putMVar var
                    return var
                mapM takeMVar vars
            close lsock
            rs `shouldBe` [BS.replicate 1000 (fromIntegral i) | i <- [1 .. 10 :: Int]]
        it "tells a connection the server is stopping" $ within $ do
            (lsock, port) <- tcpListening
            told <- newEmptyMVar
            started <- newEmptyMVar
            stop <- newTVarIO False
            done <- newEmptyMVar
            _ <- forkIO $ do
                S.runOn defaultConfig 5000000 (readTVar stop >>= check) lsock $ \conn -> do
                    putMVar started ()
                    atomically $ waitServerStoppingSTM conn
                    putMVar told ()
                putMVar done ()
            r <- C.run (client port) $ \conn -> do
                takeMVar started
                atomically $ writeTVar stop True
                E.try $ acceptStream conn
            takeMVar told
            takeMVar done
            close lsock
            case r of
                Left (ConnectionIsClosed _) -> return ()
                _ -> expectationFailure "not closed"
        it "fails to connect where nobody listens" $ within $ do
            (lsock, port) <- tcpListening
            close lsock
            r <- E.try $ C.run (client port) (\_ -> return ())
            case r of
                Left (_ :: E.IOException) -> return ()
                Right () -> expectationFailure "connected"

    describe "UNIX domain socket" $
        it "carries a stream both ways" $
            within $ do
                tmp <- getTemporaryDirectory
                let path = tmp </> "qmux-socket-test.sock"
                void (E.try (removeFile path) :: IO (Either E.IOException ()))
                lsock <- socket AF_UNIX Stream defaultProtocol
                bind lsock $ SockAddrUnix path
                listen lsock 16
                r <- withServer lsock echo $ do
                    s <- socket AF_UNIX Stream defaultProtocol
                    connect s $ SockAddrUnix path
                    C.runOn defaultConfig s (`ask` "unix")
                close lsock
                removeFile path
                r `shouldBe` "unix"

    describe "socket pair" $
        it "carries a stream both ways" $
            within $ do
                (s1, s2) <- socketPair AF_UNIX Stream defaultProtocol
                done <- newEmptyMVar
                _ <- forkIO $ do
                    _ <-
                        E.try (runSocket Server defaultConfig s2 echo) :: IO (Either E.SomeException ())
                    putMVar done ()
                r <- runSocket Client defaultConfig s1 (`ask` "pair")
                takeMVar done
                r `shouldBe` "pair"
