{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | QMux clients over sockets.
module Network.QMux.Socket.Client (
    ClientConfig (..),
    defaultClientConfig,
    run,
    runOn,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Network.QMux
import Network.QMux.Socket.Internal
import Network.Socket

data ClientConfig = ClientConfig
    { ccServerName :: HostName
    , ccPortName :: ServiceName
    , ccConfig :: Config
    , ccConnectTimeout :: Int
    -- ^ Microseconds to connect in; 0 or less for no limit
    }

defaultClientConfig :: ClientConfig
defaultClientConfig =
    ClientConfig
        { ccServerName = "127.0.0.1"
        , ccPortName = "4433"
        , ccConfig = defaultConfig
        , ccConnectTimeout = 10000000
        }

-- | Connecting to the server over TCP and running the client on the
--   connection.  The addresses of the server are tried in turn.
run :: ClientConfig -> (Connection -> IO a) -> IO a
run ClientConfig{..} client = do
    let hints = defaultHints{addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just ccServerName) (Just ccPortName)
    s <- connectAny addrs
    runOn ccConfig s client
  where
    connectAny [] = E.throwIO $ ConnectionIsTimeout "connect"
    connectAny (addr : addrs) = do
        s <- openSocket addr
        late <-
            if ccConnectTimeout > 0
                then registerDelay ccConnectTimeout
                else newTVarIO False
        r <- E.try $ connectWith s (addrAddress addr) (readTVar late >>= check)
        case r of
            Right (Right ()) -> return s
            Right (Left ()) -> next s
            Left (e :: E.IOException)
                | null addrs -> close s >> E.throwIO e
                | otherwise -> next s
      where
        next s = close s >> connectAny addrs

-- | Running the client on a connected socket of any family, which is
--   closed when the client is done.
runOn :: Config -> Socket -> (Connection -> IO a) -> IO a
runOn conf = sessionOn Client conf retry
