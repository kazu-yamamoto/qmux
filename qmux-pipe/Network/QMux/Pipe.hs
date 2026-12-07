{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | QMux over a pair of POSIX pipes: one to receive from, one to send
--   to, such as the standard input and output of a child process.
module Network.QMux.Pipe (
    Connection,
    pipeByteStream,
    runPipe,
    module Network.QMux,
) where

import Control.Concurrent (threadWaitReadSTM, threadWaitWriteSTM)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Internal (createAndTrim)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef
import Foreign.C.Error (eAGAIN, eINTR, eWOULDBLOCK, getErrno, throwErrno)
import Foreign.Ptr (castPtr)
import GHC.Conc (closeFdWith)
import Network.Socket (SockAddr (..))
import System.Posix.IO (FdOption (..), closeFd, setFdOption)
import System.Posix.Internals (c_read, c_write)
import System.Posix.Types (Fd (..))

import Network.QMux

-- | A QMux connection over pipes.
newtype Connection = Connection Session

instance HasSession Connection where
    toSession (Connection sess) = sess

-- | Two pipes as the byte stream under QMux: what is received is read
--   from the first, what is sent is written to the second.  Both are put
--   in non-blocking mode, and both are closed by 'bsClose'.
pipeByteStream :: Fd -> Fd -> IO ByteStream
pipeByteStream rfd wfd = do
    setFdOption rfd NonBlockingRead True
    setFdOption wfd NonBlockingRead True
    ropen <- newMVar True
    wopen <- newMVar True
    return
        ByteStream
            { bsRecvWith = recvWith rfd
            , bsSendWith = sendWith wfd
            , -- The reader sees the end once what is in the pipe is read.
              bsShutdownWith = \_ -> closeOnce wopen wfd
            , bsClose = closeOnce ropen rfd >> closeOnce wopen wfd
            , -- No addresses, as with a socket pair.
              bsSockAddrs = (SockAddrUnix "", SockAddrUnix "")
            }

-- | Closing a descriptor no more than once, telling the IO manager.
closeOnce :: MVar Bool -> Fd -> IO ()
closeOnce open fd = modifyMVar_ open $ \o -> do
    when o $ closeFdWith closeFd fd
    return False

-- | Running QMux over two pipes as the given end, closing them when done.
runPipe :: Role -> Config -> Fd -> Fd -> (Connection -> IO a) -> IO a
runPipe role conf rfd wfd body = do
    bs <- pipeByteStream rfd wfd `E.onException` (closeFd rfd >> closeFd wfd)
    runSession role conf bs (body . Connection)

----------------------------------------------------------------

recvWith :: Fd -> STM a -> IO (Either a ByteString)
recvWith fd giveUp = loop
  where
    loop = do
        r <- readOnce fd
        case r of
            Just bs -> return $ Right bs
            Nothing -> do
                w <- waitFor (threadWaitReadSTM fd) giveUp
                case w of
                    Left a -> return $ Left a
                    Right () -> loop

-- | What is there, "" at the end, or 'Nothing' if nothing is yet.
readOnce :: Fd -> IO (Maybe ByteString)
readOnce fd@(Fd cfd) = do
    blocked <- newIORef False
    bs <- createAndTrim bufferSize $ \p -> do
        let go = do
                n <- c_read cfd p $ fromIntegral bufferSize
                if n >= 0
                    then return $ fromIntegral n
                    else do
                        e <- getErrno
                        if
                            | e == eINTR -> go
                            | e == eAGAIN || e == eWOULDBLOCK -> do
                                writeIORef blocked True
                                return 0
                            | otherwise -> throwErrno $ "read " ++ show fd
        go
    b <- readIORef blocked
    return $ if b then Nothing else Just bs

sendWith :: Fd -> [ByteString] -> STM a -> IO (Either a ())
sendWith fd@(Fd cfd) bss0 giveUp = go bss0
  where
    go [] = return $ Right ()
    go (bs : bss)
        | BS.null bs = go bss
        | otherwise = do
            n <- unsafeUseAsCStringLen bs $ \(p, len) ->
                c_write cfd (castPtr p) $ fromIntegral len
            if n >= 0
                then go (BS.drop (fromIntegral n) bs : bss)
                else do
                    e <- getErrno
                    if
                        | e == eINTR -> go (bs : bss)
                        | e == eAGAIN || e == eWOULDBLOCK -> do
                            w <- waitFor (threadWaitWriteSTM fd) giveUp
                            case w of
                                Left a -> return $ Left a
                                Right () -> go (bs : bss)
                        -- EPIPE among them: the reader has gone.
                        | otherwise -> throwErrno $ "write " ++ show fd

-- | Waiting until the descriptor is ready or the give-up succeeds.
waitFor :: IO (STM (), IO ()) -> STM a -> IO (Either a ())
waitFor register giveUp = do
    (ready, unregister) <- register
    atomically ((Right <$> ready) `orElse` (Left <$> giveUp))
        `E.finally` unregister

bufferSize :: Int
bufferSize = 16384
