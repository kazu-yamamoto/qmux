{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TLSSpec where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Network.Socket
import qualified Network.TLS as TLS
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux.TLS
import qualified Network.QMux.TLS.Client as C
import qualified Network.QMux.TLS.Server as S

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
withServer server body = do
    sc <- serverConfig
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
