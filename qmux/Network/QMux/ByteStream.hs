{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | What QMux runs over: an ordered, reliable byte stream in both
--   directions (draft-ietf-quic-qmux-02 Sec 1), used without blocking.
--   Each operation gives up once the 'STM' action given succeeds.
module Network.QMux.ByteStream (
    ByteStream (..),
    newByteStreamPair,
) where

import Control.Concurrent.STM
import qualified Data.ByteString as BS
import Network.Socket (SockAddr (..))

import Network.QMux.Imports

-- | A byte stream as QMux uses it.  qmux-socket, qmux-tls and qmux-pipe
--   make them over sockets, TLS and pipes.
data ByteStream = ByteStream
    { bsRecvWith :: forall a. STM a -> IO (Either a ByteString)
    -- ^ What has arrived, or "" once the peer has shut down its sending
    --   side.  Given up in the middle of a record of the layer below, it
    --   may be that nothing more can be received.
    , bsSendWith :: forall a. [ByteString] -> STM a -> IO (Either a ())
    -- ^ Sending all of it.  After 'Left', part of it may have gone, and
    --   nothing but 'bsShutdownWith' and 'bsClose' may be used.
    , bsShutdownWith :: forall a. STM a -> IO ()
    -- ^ Shutting down our sending side gracefully, as far as it goes.
    , bsClose :: IO ()
    -- ^ Releasing what it holds, at once.  Only after nothing else uses it.
    , bsSockAddrs :: (SockAddr, SockAddr)
    -- ^ Our address and the peer's; @SockAddrUnix ""@ for none, as an
    --   unnamed UNIX domain socket has
    }

-- | One direction: what is on the way, and whether its sender has shut down.
data Pipe = Pipe (TBQueue ByteString) (TVar Bool)

newPipe :: IO Pipe
newPipe = Pipe <$> newTBQueueIO 64 <*> newTVarIO False

-- | Two ends of a byte stream in memory, for testing and for the stream
--   layer in one process.
newByteStreamPair :: IO (ByteStream, ByteStream)
newByteStreamPair = do
    p1 <- newPipe
    p2 <- newPipe
    return (end p1 p2, end p2 p1)
  where
    end (Pipe rq reof) (Pipe sq seof) =
        ByteStream
            { bsRecvWith = \giveUp ->
                atomically $ (Right <$> recv) `orElse` (Left <$> giveUp)
            , bsSendWith = \bss giveUp -> send (filter (not . BS.null) bss) giveUp
            , bsShutdownWith = \_ -> atomically $ writeTVar seof True
            , bsClose = atomically $ writeTVar seof True
            , bsSockAddrs = (SockAddrUnix "", SockAddrUnix "")
            }
      where
        recv = do
            mx <- tryReadTBQueue rq
            case mx of
                Just x -> return x
                Nothing -> do
                    eof <- readTVar reof
                    if eof then return "" else retry
        send [] _ = return $ Right ()
        send (x : xs) giveUp = do
            r <- atomically $ (Right <$> put x) `orElse` (Left <$> giveUp)
            case r of
                Left a -> return $ Left a
                Right () -> send xs giveUp
        put x = do
            eof <- readTVar seof
            -- Sent after shutting down: lost, as on a socket.
            unless eof $ writeTBQueue sq x
