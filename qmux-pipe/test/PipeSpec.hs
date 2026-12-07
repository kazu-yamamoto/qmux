{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module PipeSpec where

import Control.Concurrent
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import System.Posix.IO (FdOption (..), createPipe, queryFdOption)
import System.Posix.Types (Fd)
import System.Timeout (timeout)
import Test.Hspec

import Network.QMux.Pipe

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

-- | A client and a server over two pipes, with the descriptors used.
pair
    :: (Connection -> IO a) -> (Connection -> IO ()) -> IO (a, [Fd])
pair client server = do
    (r1, w1) <- createPipe
    (r2, w2) <- createPipe
    done <- newEmptyMVar
    _ <- forkIO $ do
        r <- E.try $ runPipe Server defaultConfig r1 w2 server
        putMVar done (r :: Either QUICException ())
    x <- runPipe Client defaultConfig r2 w1 client
    _ <- takeMVar done
    return (x, [r1, w1, r2, w2])

isClosed :: Fd -> IO Bool
isClosed fd = do
    r <- E.try $ queryFdOption fd NonBlockingRead
    return $ case r of
        Left (_ :: E.IOException) -> True
        Right _ -> False

spec :: Spec
spec = describe "runPipe" $ do
    it "carries a stream both ways" $ within $ do
        (r, _) <- pair (`ask` "hello") echo
        r `shouldBe` "hello"
    it "carries more than the windows and the pipes hold" $ within $ do
        let dat = BS.replicate 5000000 0x62
        (r, _) <- pair (`ask` dat) echo
        r `shouldBe` dat
    it "tells the client the server has closed" $ within $ do
        (r, _) <- pair (E.try . acceptStream) (\_ -> return ())
        case r of
            Left (ConnectionIsClosed _) -> return ()
            Left e -> expectationFailure $ "not closed: " ++ show e
            Right _ -> expectationFailure "a stream came"
    it "closes the descriptors when done" $ within $ do
        (_, fds) <- pair (`ask` "x") echo
        mapM isClosed fds `shouldReturn` [True, True, True, True]
