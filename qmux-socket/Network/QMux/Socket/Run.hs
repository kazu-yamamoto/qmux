{-# LANGUAGE ScopedTypeVariables #-}

-- | Connecting, listening and accepting, for a QMux over a socket of
--   any kind: plain, or TLS (qmux-tls).
module Network.QMux.Socket.Run (
    connectTCP,
    listenTCP,
    serveSockets,
    setUserTimeout,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (forM, forM_, void)
import Network.QMux (Config (..), Milliseconds (..), TransportParameters (..))
import Network.Socket
import System.ThreadManager

-- | A TCP connection to the server, its addresses tried in turn, each
--   given up on after the microseconds given (0 or less for no limit).
connectTCP :: HostName -> ServiceName -> Int -> IO Socket
connectTCP host port tmout = do
    let hints = defaultHints{addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just host) (Just port)
    connectAny addrs
  where
    connectAny [] = E.throwIO $ userError "connectTCP: no address"
    connectAny (addr : addrs) = do
        s <- openSocket addr
        late <- if tmout > 0 then registerDelay tmout else newTVarIO False
        r <- E.try $ connectWith s (addrAddress addr) (readTVar late >>= check)
        case r of
            Right (Right ()) -> noDelay s >> return s
            Right (Left ())
                | null addrs -> close s >> E.throwIO (userError "connectTCP: timed out")
                | otherwise -> next s
            Left (e :: E.IOException)
                | null addrs -> close s >> E.throwIO e
                | otherwise -> next s
      where
        next s = close s >> connectAny addrs

-- | A TCP socket listening on the address.
listenTCP :: (HostName, ServiceName) -> IO Socket
listenTCP (host, port) = do
    let hints = defaultHints{addrSocketType = Stream, addrFlags = [AI_PASSIVE]}
    -- getAddrInfo answers at least one or throws.
    addr : _ <- getAddrInfo (Just hints) (Just host) (Just port)
    E.bracketOnError (openSocket addr) close $ \s -> do
        setSocketOption s ReuseAddr 1
        bind s $ addrAddress addr
        listen s 1024
        return s

-- | Accepting on the listening sockets until the 'STM' action succeeds,
--   each connection served in a thread of its own and given the 'STM'
--   action which succeeds once the server stops.  The connections then
--   get the microseconds given to finish.  The connection's socket is
--   the server's to close.
serveSockets
    :: Int -> STM () -> [Socket] -> (STM () -> Socket -> IO ()) -> IO ()
serveSockets grace stop lsocks server = do
    mgr <- newThreadManager
    stopGracefullyAfter mgr grace (acceptAll mgr) $ \_ -> return ()
  where
    acceptAll mgr = do
        ms <- forM lsocks $ \lsock ->
            forkManagedResult mgr "QMux acceptor" $ accepting mgr lsock
        forM_ ms $ void . atomically . waitManagedSTM
    accepting mgr lsock = do
        r <- E.try $ acceptWith lsock stop
        case r of
            -- Out of descriptors, say: a moment for some to be closed.
            Left (_ :: E.IOException) -> do
                threadDelay 100000
                accepting mgr lsock
            Right (Left ()) -> return ()
            Right (Right (s, _)) -> do
                noDelay s
                forkManaged mgr "QMux connection" $ connection mgr s
                accepting mgr lsock
    -- What the connection ended with is its own business; only being
    -- stopped goes on.
    connection mgr s =
        server (waitStoppingSTM mgr) s `E.catch` \(e :: E.SomeException) ->
            case E.fromException e of
                Just (E.SomeAsyncException _) -> E.throwIO e
                Nothing -> return ()

-- | Sending what is written at once: a small record, a MAX_STREAM_DATA
--   say, held back for the ACK of the last one stalls the peer.  Only for
--   TCP; other sockets refuse it, and lose nothing.
noDelay :: Socket -> IO ()
noDelay s =
    setSocketOption s NoDelay 1 `E.catch` \(_ :: E.IOException) -> return ()

-- | Limiting how long TCP retransmits unacknowledged data to our idle
--   timeout: QMux cannot see acknowledgments, so a peer which is gone is
--   TCP's to notice (quicwg/qmux#81).  Nothing where it is not supported.
setUserTimeout :: Config -> Socket -> IO ()
setUserTimeout conf s
    | ms > 0 && isSupportedSocketOption UserTimeout =
        setSocketOption s UserTimeout (fromIntegral ms)
            `E.catch` \(_ :: E.IOException) -> return ()
    | otherwise = return ()
  where
    Milliseconds ms = tpMaxIdleTimeout $ confParameters conf
