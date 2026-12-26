{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Running QMux (draft-ietf-quic-qmux-02) over a byte stream: a reader
--   and a writer thread under the stream layer.  Neither blocks beyond
--   what gives up: each receive and send gives up on the conditions that
--   end the connection, and nothing is thrown to them.
module Network.QMux.Run (
    Config (..),
    defaultConfig,
    runSession,
) where

import Control.Concurrent (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as Short
import GHC.IO.Exception (IOErrorType (TimeExpired))
import System.IO (fixIO)
import System.IO.Error (ioeGetErrorType)
import System.ThreadManager (
    Managed,
    forkManagedResult,
    newThreadManager,
    stopGracefullyAfter,
    waitManagedSTM,
 )
import System.Watchdog (Watchdog, WatchdogFor (..))
import System.Watchdog qualified as W

import Network.QMux.ByteStream
import Network.QMux.DatagramQ
import Network.QMux.Imports
import Network.QMux.Parameters
import Network.QMux.Receiver
import Network.QMux.Record
import Network.QMux.Sender
import Network.QMux.Session
import Network.QMux.Types
import Network.QMux.Types.Role

-- | How 'runSession' runs a connection.
data Config = Config
    { confParameters :: TransportParameters
    -- ^ What we tell the peer
    , confCloseGrace :: Int
    -- ^ How long, in microseconds, to wait for the peer to shut down its
    --   sending side once we have closed
    , confRemembered :: Maybe TransportParameters
    -- ^ The peer's parameters from an earlier connection, to send under
    --   before its own arrive: 0-RTT (draft-ietf-quic-qmux-02 Sec 8.2)
    , confOnPeerParameters :: TransportParameters -> IO ()
    -- ^ Told the peer's parameters once they arrive, e.g. to remember them
    , confEarlyDataRejected :: TransportParameters -> IO Bool
    -- ^ With 'confRemembered', given the server's parameters when they
    --   arrive: whether it rejected early data which the layer below
    --   could not re-send, so the streams are to be reset.  It may throw
    --   to end the connection instead, e.g. for another protocol.
    , confSendAfterRejected :: IO ()
    -- ^ Letting the layer below send again once the streams are reset,
    --   if it held back what followed rejected early data
    }

-- | 'defaultTransportParameters', a second for the peer's shutdown, and
--   no 0-RTT.
defaultConfig :: Config
defaultConfig =
    Config
        { confParameters = defaultTransportParameters
        , confCloseGrace = 1000000
        , confRemembered = Nothing
        , confOnPeerParameters = \_ -> return ()
        , confEarlyDataRejected = \_ -> return False
        , confSendAfterRejected = return ()
        }

----------------------------------------------------------------

-- | A connection, as its idle timer sees it: how long it may stay idle,
--   whether to keep it alive, and how.
data Idle

instance WatchdogFor Idle where
    data ContextFor Idle = Idle (IO (Maybe Microseconds)) (IO Bool) (IO ())
    decide _ (Idle getTimeout getBusy ping) = do
        mto <- getTimeout
        busy <- getBusy
        return $ case mto of
            Nothing -> W.unlimited
            Just (Microseconds us)
                | busy -> W.setTimeoutProbing (fromIntegral us) ping
                | otherwise -> W.setTimeout $ fromIntegral us

data QMux = QMux
    { qRole :: Role
    , qConfig :: Config
    , qStream :: ByteStream
    , qSession :: Session
    , qControlQ :: TQueue QFrame
    -- ^ Frames to send ahead of stream data and DATAGRAMs
    , qDatagramQ :: TQueue ByteString
    , qPeerParams :: TVar (Maybe TransportParameters)
    , qClose :: TVar (Maybe (Maybe Frame))
    -- ^ Asked to close: with the CONNECTION_CLOSE to send, if any
    , qCloseDeadline :: TVar (STM ())
    -- ^ Succeeds once the peer has had its time to shut down after a close
    , qClosed :: TVar Bool
    -- ^ Our sending side is shut down, or given up on
    , qIdle :: Watchdog Idle
    , qBusy :: TVar Int
    -- ^ How many 'Network.QMux.IO.keepAlive's are running
    , qPingSent :: IORef Int64
    -- ^ The greatest QX_PING sequence number sent, 0 for none
    , qPingRecv :: IORef (Maybe Int64)
    , qNormalClose :: IORef (Maybe ApplicationProtocolError)
    -- ^ The code a normal end is closed with instead of NO_ERROR
    , qSendLock :: MVar ()
    -- ^ Held by the writer from taking frames to sending them, and by a
    --   reset of the streams, which drops what is queued
    }

-- | Running the application over a byte stream as one end of a QMux
--   connection.  Once the application returns, the connection is closed:
--   with NO_ERROR if it returned, or as quic does if it threw.
runSession :: Role -> Config -> ByteStream -> (Session -> IO a) -> IO a
runSession role conf bs app = do
    q <- newQMux role conf bs
    mgr <- newThreadManager
    let grace = confCloseGrace conf
    stopGracefullyAfter mgr grace (body mgr q) (\_ -> bsClose bs)
  where
    body mgr q = W.withWatchdog (qIdle q) (lastResort q) $ do
        rd <- forkManagedResult mgr "QMux reader" $ reader q
        wr <- forkManagedResult mgr "QMux writer" $ writer q
        apl <- forkManagedResult mgr "QMux application" $ app $ qSession q
        r <- atomically $ (Left <$> waitManagedSTM apl) `orElse` (Right <$> ended q)
        case r of
            Left ex -> finish q rd wr ex
            Right why -> do
                -- What the application waits on in the connection throws
                -- why it ended; one which waits on nothing there is given
                -- up on, as quic does, and stopped with the others.
                expired <- registerDelay appGracePeriod
                mex <-
                    atomically $
                        (Just <$> waitManagedSTM apl)
                            `orElse` (Nothing <$ (readTVar expired >>= check))
                finish q rd wr $ fromMaybe (Left why) mex
    finish q rd wr ex0 = do
        ex <- aborted q ex0
        closeFor q ex
        waitBoth q rd wr
        either E.throwIO return ex
    -- The reader and the writer have watched the idle timer and ended by
    -- now; this only stops what is left.
    lastResort q = endWith q (ConnectionIsTimeout "idle timeout") Nothing

-- | Why the connection has ended, once it has.
ended :: QMux -> STM E.SomeException
ended q = readTVar (sessionEnd $ qSession q) >>= maybe retry return

-- | How long the application has to finish by itself once the connection
--   has ended without it (microseconds), as quic gives it.
appGracePeriod :: Int
appGracePeriod = 1000000

-- | Waiting for the writer to shut down and the reader to see the peer do
--   so, or for the peer's time to be up.
waitBoth :: QMux -> Managed () -> Managed () -> IO ()
waitBoth q rd wr = atomically $ (done rd >> done wr) `orElse` deadline
  where
    done m = void $ waitManagedSTM m
    deadline = join $ readTVar $ qCloseDeadline q

-- | The session's transport ends the connection through this: made
--   lazily, as quic makes its connection.
newQMux :: Role -> Config -> ByteStream -> IO QMux
newQMux qRole qConfig qStream = fixIO $ \ ~q -> do
    qControlQ <- newTQueueIO
    qDatagramQ <- newTQueueIO
    qPeerParams <- newTVarIO Nothing
    qClose <- newTVarIO Nothing
    qCloseDeadline <- newTVarIO retry
    qClosed <- newTVarIO False
    qPingRecv <- newIORef Nothing
    qNormalClose <- newIORef Nothing
    qPingSent <- newIORef 0
    qBusy <- newTVarIO 0
    qSendLock <- newMVar ()
    let mine = confParameters qConfig
        idle = do
            peer <- readTVarIO qPeerParams
            return $ idleTimeout mine peer
        busy = (> 0) <$> readTVarIO qBusy
        -- The watchdog's probe: it must return at once, and enqueueing does.
        ping = do
            n <- atomicModifyIORef' qPingSent $ \m -> (m + 1, m + 1)
            atomically $ writeTQueue qControlQ $ QxPing n
    qIdle <- W.newWatchdog $ Idle idle busy ping
    let keepAlive' :: IO a -> IO a
        keepAlive' = E.bracket_ (change 1) (change (-1))
          where
            -- Changed, so that the watchdog decides again.
            change n = do
                atomically $ modifyTVar' qBusy (+ n)
                W.update id qIdle
        transport =
            Transport
                { tSendControl = atomically . mapM_ (writeTQueue qControlQ . QFrame)
                , tSendDatagram = sendDatagram' (confRemembered qConfig) qPeerParams qDatagramQ
                , tIsClosed = (||) <$> readTVarIO qClosed <*> (isJust <$> readTVarIO qClose)
                , tKeepAlive = keepAlive'
                , tAbort = \err why ->
                    endWith q (ApplicationProtocolErrorIsSent err why) $
                        Just $
                            ConnectionCloseApp err why
                , tPing = ping
                , tSetNormalClose = writeIORef qNormalClose . Just
                , tSockAddrs = return $ bsSockAddrs qStream
                , -- The round trip is the layer below's to know.
                  tProbeTimeout = return $ Microseconds 1000000
                }
    dq <- newDatagramQ
    qSession <- newSession qRole (tpLimits mine) dq transport noHooks
    case confRemembered qConfig of
        Just old -> setPeerLimits qSession $ tpLimits old
        Nothing -> return ()
    return QMux{..}
  where
    noHooks = StreamHooks (\_ _ -> return ()) (\_ _ _ -> return ())

-- | The limits to send under, as the peer's parameters set them.
setPeerLimits :: Session -> Limits -> IO ()
setPeerLimits sess lim = do
    writeIORef (peerLimits sess) lim
    setTxMaxData sess $ limMaxData lim
    setTxMaxStreams sess $ limMaxStreamsBidi lim
    setTxUniMaxStreams sess $ limMaxStreamsUni lim

-- | RFC 9000 Sec 10.1: the smaller of the two, where either is given.
idleTimeout
    :: TransportParameters -> Maybe TransportParameters -> Maybe Microseconds
idleTimeout mine mpeer = case filter (> 0) [ours, theirs] of
    [] -> Nothing
    ms -> Just $ milliToMicro $ minimum ms
  where
    ours = tpMaxIdleTimeout mine
    theirs = maybe 0 tpMaxIdleTimeout mpeer

-- | A DATAGRAM goes in one record and must be within the peer's limit
--   (draft-ietf-quic-qmux-02 Sec 9.1, RFC 9221 Sec 3).
sendDatagram'
    :: Maybe TransportParameters
    -> TVar (Maybe TransportParameters)
    -> TQueue ByteString
    -> ByteString
    -> IO ()
sendDatagram' remembered peerVar dq dat = do
    mpeer <- readTVarIO peerVar
    case mpeer <|> remembered of
        Nothing -> E.throwIO $ ConnectionIsClosed "Cannot send DATAGRAM yet"
        Just peer -> do
            let limit = tpMaxDatagramFrameSize peer
                siz = 1 + BS.length (encodeInt $ fromIntegral $ BS.length dat) + BS.length dat
            when (limit == 0) $
                E.throwIO $
                    ConnectionIsClosed "DATAGRAM not supported by peer"
            when (siz > limit || siz > tpMaxRecordSize peer) $
                E.throwIO $
                    ConnectionIsClosed "DATAGRAM size violation"
            atomically $ writeTQueue dq dat

----------------------------------------------------------------

-- | Recording why the connection ended, if nothing has yet, and asking for
--   the close: the CONNECTION_CLOSE given, if any, and the shutdown.
endWith :: QMux -> QUICException -> Maybe Frame -> IO ()
endWith q why mframe = do
    late <- registerDelay $ confCloseGrace $ qConfig q
    atomically $ do
        let sess = qSession q
        old <- readTVar $ sessionEnd sess
        when (isNothing old) $ do
            writeTVar (sessionEnd sess) $ Just $ E.toException why
            writeTVar (sessionEndCause sess) $ Just $ E.toException why
        asked <- readTVar $ qClose q
        when (isNothing asked) $ do
            writeTVar (qClose q) $ Just mframe
            writeTVar (qCloseDeadline q) $ readTVar late >>= check

-- | What the application returned, or the abort it asked for before.
aborted
    :: QMux -> Either E.SomeException a -> IO (Either E.SomeException a)
aborted q ex@(Right _) = do
    end <- readTVarIO $ sessionEnd $ qSession q
    return $ case end >>= E.fromException of
        Just e@ApplicationProtocolErrorIsSent{} -> Left $ E.toException e
        _ -> ex
aborted _ ex = return ex

-- | The CONNECTION_CLOSE of a normal end.
normalClose :: QMux -> IO Frame
normalClose q = do
    mcode <- readIORef $ qNormalClose q
    return $ case mcode of
        Nothing -> ConnectionClose NoError 0 ""
        Just err -> ConnectionCloseApp err ""

-- | Closing for the application, as quic does.
closeFor :: QMux -> Either E.SomeException a -> IO ()
closeFor q (Right _) = do
    frame <- normalClose q
    endWith q (ConnectionIsClosed "connection is closed") $ Just frame
closeFor q (Left se)
    | Just e@(ApplicationProtocolErrorIsSent err desc) <- E.fromException se =
        endWith q e $ Just $ ConnectionCloseApp err desc
    | Just (e :: QUICException) <- E.fromException se =
        endWith q e $ Just $ ConnectionClose NoError 0 ""
    | otherwise =
        endWith q (BadThingHappen se) $
            Just $
                ConnectionClose InternalError 0 "internal error"

----------------------------------------------------------------

data Stop = Timeout | Abandon

-- | Taking records off what arrives and handing their frames to the
--   stream layer, until the peer shuts down its sending side.
reader :: QMux -> IO ()
reader q = loop "" True
  where
    QMux{..} = q
    maxRecv = tpMaxRecordSize $ confParameters qConfig
    giveUp =
        (Timeout <$ W.timedOutSTM qIdle)
            `orElse` (Abandon <$ join (readTVar qCloseDeadline))
    loop buf first = do
        er <- E.try $ bsRecvWith qStream giveUp
        case er of
            Left (e :: E.SomeException)
                | isAsyncException e -> E.throwIO e
                | otherwise -> endWith q (transportFailure e) Nothing
            Right (Left Timeout) -> endWith q (ConnectionIsTimeout "idle timeout") Nothing
            Right (Left Abandon) -> return ()
            Right (Right bs)
                | BS.null bs ->
                    -- RFC 9000 Sec 10.1 has no such end; the peer shut
                    -- down without a word, as at its idle timeout.
                    endWith q (ConnectionIsClosed "the peer shut down") Nothing
                | otherwise -> records (buf <> bs) first
    records buf first = do
        closing <- isJust <$> readTVarIO qClose
        case parseRecord maxRecv buf of
            _ | closing -> loop "" first -- draining
            Left (err, why) -> violation err why
            Right Incomplete -> loop buf first
            Right (Parsed frames rest) -> do
                W.update id qIdle
                ok <- handleRecord frames first
                when ok $ records rest False
    violation err why = endWith q (TransportErrorIsSent err why) $ Just $ ConnectionClose err 0 why
    handleRecord frames first = do
        r <- decodeRecordFrames frames
        case r of
            Left (err, why) -> False <$ violation err why
            Right qframes -> do
                er <- E.try $ handleFrames first qframes
                case er of
                    Right () -> return True
                    Left e@(TransportErrorIsSent err why) ->
                        False <$ endWith q e (Just $ ConnectionClose err 0 why)
                    Left e -> False <$ endWith q e Nothing
    handleFrames _ [] = return ()
    handleFrames first (f : fs) = do
        case f of
            QxTransportParameters bs
                | first -> peerParameters bs
            _
                -- Sec 4.2: the first frame and only the first.
                | first || isTP f ->
                    closeConnection qSession ProtocolViolation "QX_TRANSPORT_PARAMETERS not first"
            QFrame frame -> handleFrame frame
            QxPing n -> do
                prev <- readIORef qPingRecv
                when (maybe False (n <=) prev) $
                    closeConnection qSession ProtocolViolation "QX_PING not increasing"
                writeIORef qPingRecv $ Just n
                atomically $ writeTQueue qControlQ $ QxPingResponse n
            -- Sec 4.3: never above what we sent.  The record has reset
            -- the idle timer already.
            QxPingResponse n -> do
                sent <- readIORef qPingSent
                when (n > sent || n <= 0) $
                    closeConnection qSession ProtocolViolation "QX_PING response to nothing"
            _ -> return ()
        handleFrames False fs
    isTP QxTransportParameters{} = True
    isTP _ = False
    peerParameters bs = case decodeTransportParameters bs of
        Left why -> closeConnection qSession TransportParameterError why
        Right tp -> do
            case confRemembered qConfig of
                Just old -> do
                    rejected <- confEarlyDataRejected qConfig tp
                    if
                        | rejected -> startOver tp
                        -- RFC 9000 Sec 7.4.1: for 0-RTT accepted, or
                        -- rejected and re-sent as it was.
                        | lowers0RTTLimits old tp ->
                            closeConnection qSession ProtocolViolation "0-RTT limits lowered"
                        | otherwise -> do
                            setPeerLimits qSession $ tpLimits tp
                            -- The first frame: nothing has raised these yet.
                            resetTxStreamLimits qSession $ tpLimits tp
                Nothing -> setPeerLimits qSession $ tpLimits tp
            atomically $ writeTVar qPeerParams $ Just tp
            confOnPeerParameters qConfig tp
            -- The idle timeout may have changed.
            W.update id qIdle
    handleFrame frame = case frame of
        Padding{} -> return ()
        StreamF sid off _ _ -> do
            -- Sec 4.1: each stream's data in order.
            mnext <- nextRxOffset qSession sid
            when (fromMaybe 0 mnext /= off) $
                closeConnection qSession ProtocolViolation "STREAM data out of order"
            processStreamFrame qSession frame
        ConnectionClose NoError _ why -> peerClosed $ ConnectionIsClosed why
        ConnectionClose err _ why -> peerClosed $ TransportErrorIsReceived err why
        ConnectionCloseApp err why -> do
            -- The application's normal end is one closed with no error.
            normal <- (== Just err) <$> readIORef qNormalClose
            peerClosed $
                if normal
                    then ConnectionIsClosed why
                    else ApplicationProtocolErrorIsReceived err why
        Datagram _ dat -> do
            let limit = tpMaxDatagramFrameSize $ confParameters qConfig
            when (limit == 0) $
                closeConnection qSession ProtocolViolation "DATAGRAM not supported"
            when (BS.length dat > limit) $
                closeConnection qSession ProtocolViolation "DATAGRAM size violation"
            writeDatagramQ (recvDatagramQ qSession) dat
        _ -> processStreamFrame qSession frame
    -- Sec 7.3: our sending side is shut down without a frame.
    peerClosed why = endWith q why Nothing
    -- draft-ietf-quic-qmux Sec 8.2: rejected early data is not sent.  The
    -- streams start over under the server's parameters, and the first
    -- frame sent from here is QX_TRANSPORT_PARAMETERS.
    startOver tp = withMVar qSendLock $ \_ -> do
        _ <- atomically $ (,) <$> flushTQueue qControlQ <*> flushTQueue qDatagramQ
        resetStreamsForRejected qSession $ tpLimits tp
        setPeerLimits qSession $ tpLimits tp
        let mine = encodeTransportParameters $ confParameters qConfig
        atomically $ writeTQueue qControlQ $ QxTransportParameters mine
        confSendAfterRejected qConfig

----------------------------------------------------------------

-- | Sending QX_TRANSPORT_PARAMETERS first, then records of what the
--   stream layer has for the peer, until asked to close.
writer :: QMux -> IO ()
writer q = do
    let tp = encodeTransportParameters $ confParameters qConfig
    ok <- withMVar qSendLock $ \_ -> sendRecord [QxTransportParameters tp]
    if ok then loop else shutdown
  where
    QMux{..} = q
    -- Only what ends the connection: a send given up on is a record cut.
    giveUp =
        W.timedOutSTM qIdle
            `orElse` join (readTVar qCloseDeadline)
    sendRecord qframes = do
        mpeer <- readTVarIO qPeerParams
        -- In 0-RTT, the size remembered.
        let siz = maybe defaultMaxRecordSize tpMaxRecordSize $ mpeer <|> confRemembered qConfig
        bss <- encodeRecord siz $ map (cutReason siz) qframes
        r <- E.try $ bsSendWith qStream bss giveUp
        case r of
            Left (e :: E.SomeException)
                | isAsyncException e -> E.throwIO e
                | otherwise -> do
                    atomically $ writeTVar qClosed True
                    endWith q (transportFailure e) Nothing
                    return False
            Right (Left ()) -> do
                atomically $ writeTVar qClosed True
                return False
            Right (Right ()) -> do
                -- Any record, QX_PING alone too (draft Sec 7.1): a peer
                -- which is gone is the underlying transport's to notice.
                W.update id qIdle
                return True
    loop = do
        next <-
            atomically $
                (Left <$> (readTVar qClose >>= maybe retry return))
                    `orElse` (Right <$> work)
        case next of
            Left mframe -> do
                -- What the application queued before it was done goes
                -- first on a normal close: the transport below loses
                -- nothing, so neither do we.
                g <- graceful mframe
                flushed <- if g then flush else return True
                -- Sec 7.2: the CONNECTION_CLOSE, if any, and the shutdown.
                ok <-
                    if flushed
                        then maybe (return True) (sendRecord . (: []) . QFrame) mframe
                        else return False
                when ok shutdown
            Right () -> do
                ok <- withMVar qSendLock $ \_ -> sendSome
                when ok loop
    graceful mframe = (== mframe) . Just <$> normalClose q
    flush = do
        more <- atomically $ (True <$ work) `orElse` return False
        if more
            then do
                ok <- withMVar qSendLock $ \_ -> sendSome
                if ok then flush else return False
            else return True
    -- Something to send: frames of the peer's to answer at once, and the
    -- rest once its transport parameters are known.
    work = do
        ctrl <- not <$> isEmptyTQueue qControlQ
        known <- (|| isJust (confRemembered qConfig)) . isJust <$> readTVar qPeerParams
        strm <- not <$> isEmptyStreamSTM qSession
        dgram <- not <$> isEmptyTQueue qDatagramQ
        check $ ctrl || (known && (strm || dgram))
    sendSome = do
        mpeer <- readTVarIO qPeerParams
        -- Sending under the remembered limits until the peer's own.
        let mlim = mpeer <|> confRemembered qConfig
            budget = maybe defaultMaxRecordSize tpMaxRecordSize mlim
        ctrls <- atomically $ takeControls budget id
        dgrams <- case mlim of
            Nothing -> return []
            Just _ -> atomically $ takeDatagrams (budget - sizeOf ctrls) id
        let used = sizeOf ctrls + sum (map datagramSize dgrams)
            room = budget - used
        msf <- case mlim of
            Just _ | room > 64 -> takeStreamFrames qSession room
            _ -> return Nothing
        let sframes = maybe [] sfFrames msf
            qframes = ctrls ++ map (QFrame . Datagram True) dgrams ++ map QFrame sframes
        if null qframes
            then return True
            else sendingFins qSession (maybe [] sfFinished msf) $ sendRecord qframes
    -- As many as fit in a record: the rest go in the next ones.
    takeControls room build = do
        mx <- tryPeekTQueue qControlQ
        case mx of
            Just qframe
                | frameSize qframe <= room -> do
                    _ <- readTQueue qControlQ
                    takeControls (room - frameSize qframe) (build . (qframe :))
            _ -> return $ build []
    takeDatagrams room build = do
        mx <- tryPeekTQueue qDatagramQ
        case mx of
            Just dat
                | datagramSize dat <= room -> do
                    _ <- readTQueue qDatagramQ
                    takeDatagrams (room - datagramSize dat) (build . (dat :))
            _ -> return $ build []
    datagramSize dat = 1 + 8 + BS.length dat
    -- Control frames are small; an upper bound.
    sizeOf = sum . map frameSize
    frameSize (QxTransportParameters bs) = 8 + 8 + BS.length bs
    frameSize (QFrame (ConnectionClose _ _ why)) = 32 + shortLength why
    frameSize (QFrame (ConnectionCloseApp _ why)) = 32 + shortLength why
    frameSize _ = 32
    shortLength = Short.length
    -- A reason too long for a record is cut, rather than not sent at all.
    cutReason siz qframe = case qframe of
        QFrame (ConnectionClose err typ why) -> QFrame $ ConnectionClose err typ $ cut why
        QFrame (ConnectionCloseApp err why) -> QFrame $ ConnectionCloseApp err $ cut why
        _ -> qframe
      where
        room = siz - 32 -- cf frameSize
        cut why
            | shortLength why <= room = why
            | otherwise = Short.toShort $ BS.take room $ Short.fromShort why
    shutdown = do
        bsShutdownWith qStream $ join (readTVar qCloseDeadline)
        atomically $ writeTVar qClosed True

-- | Why the underlying transport failed: TCP giving up on unacknowledged
--   data (ETIMEDOUT, e.g. past TCP_USER_TIMEOUT) is a timeout, the rest
--   a reset.
transportFailure :: E.SomeException -> QUICException
transportFailure e = case E.fromException e of
    Just ioe | ioeGetErrorType ioe == TimeExpired -> ConnectionIsTimeout "transport timeout"
    _ -> ConnectionIsReset
