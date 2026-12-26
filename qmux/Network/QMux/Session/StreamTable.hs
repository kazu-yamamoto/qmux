{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

module Network.QMux.Session.StreamTable (
    createStream,
    claimPeerStream,
    findStream,
    addStream,
    resetTxStreamLimits,
    resetStreamsForRejected,
    delStream,
    departStream,
    Arrival (..),
    noteRxArrival,
    nextRxOffset,
    initialRxMaxStreamData,
) where

import Control.Concurrent.STM
import Network.Control (newRxFlow, newTxFlow)
import Network.QMux.Types.Int64Map qualified as IntMap
import Network.QMux.Types.Int64Set qualified as IntSet

import Network.QMux.Imports
import Network.QMux.Session.Queue
import Network.QMux.Session.Types
import Network.QMux.Stream
import Network.QMux.Types

createStream :: HasSession c => c -> StreamId -> IO Stream
createStream conn sid = do
    strm <- addStream conn sid
    putInput conn $ InpStream strm
    return strm

-- | Recording that a peer-initiated stream is opened.  'False' if it was
--   opened before, which, for one no longer in the stream table, means that it
--   has been closed.
--
-- The skipped ids never outnumber the streams we allow the peer, as a frame
-- for a stream past that limit is refused before it gets here.
claimPeerStream :: HasSession c => c -> StreamId -> IO Bool
claimPeerStream conn sid = atomicModifyIORef' ref claim
  where
    ref
        | isUnidirectional sid = peerUniOpened (toSession conn)
        | otherwise = peerOpened (toSession conn)
    claim os@OpenedStreams{..}
        | sid >= openedNext =
            let skipped = IntSet.fromDistinctAscList [openedNext, openedNext + 4 .. sid - 4]
             in (OpenedStreams (sid + 4) (openedSkipped <> skipped), True)
        | sid `IntSet.member` openedSkipped =
            (os{openedSkipped = IntSet.delete sid openedSkipped}, True)
        | otherwise = (os, False)

findStream :: HasSession c => c -> StreamId -> IO (Maybe Stream)
findStream (toSession -> Session{..}) sid = lookupStream sid <$> readTVarIO streamTable

addStream :: HasSession c => c -> StreamId -> IO Stream
addStream conn@(toSession -> Session{..}) sid = do
    -- Read before the parameters: if a reset runs after the read, the
    -- stream is made again from the parameters it set.
    resets <- readTVarIO peerLimitsReset
    strm <-
        if sessionIsClient conn
            then do
                serverParams <- readIORef peerLimits
                let txLim = serverInitial sid serverParams
                let clientParams = sessionMyLimits
                    rxLim = clientInitial sid clientParams
                newStream (toSession conn) sid txLim rxLim
            else do
                clientParams <- readIORef peerLimits
                let txLim = clientInitial sid clientParams
                    serverParams = sessionMyLimits
                    rxLim = serverInitial sid serverParams
                newStream (toSession conn) sid txLim rxLim
    added <- atomically $ do
        resets' <- readTVar peerLimitsReset
        when (resets' == resets) $ modifyTVar' streamTable $ insertStream sid strm
        return (resets' == resets)
    if added then return strm else addStream conn sid

-- | 0-RTT rejected (RFC 9001 Sec 4.6.2): the streams the client opened
--   under the remembered limits are held to what the server gives now.
resetTxStreamLimits :: HasSession c => c -> Limits -> IO ()
resetTxStreamLimits (toSession -> Session{..}) serverParams = do
    -- With the parameters already set.
    strms <- atomically $ do
        modifyTVar' peerLimitsReset (+ 1)
        tableStreams <$> readTVar streamTable
    forM_ strms $ \strm -> do
        let sid = streamId strm
        when (sid >= 0 && isClientInitiated sid) $
            resetTxMaxStreamData strm $
                serverInitial sid serverParams

-- | 0-RTT rejected (draft-ietf-quic-qmux Sec 8.2, RFC 9001 Sec 4.6.2):
--   the early data is not sent, so the streams, their IDs and the flow
--   control start over under the limits the server gives now.  The streams
--   made so far are stale, and what they queued is dropped.
resetStreamsForRejected :: HasSession c => c -> Limits -> IO ()
resetStreamsForRejected (toSession -> Session{..}) serverParams = do
    strms <- atomically $ do
        modifyTVar' sessionEpoch (+ 1)
        modifyTVar' peerLimitsReset (+ 1)
        strms <- tableStreams <$> readTVar streamTable
        writeTVar streamTable emptyStreamTable
        writeTVar departedStreams IntMap.empty
        writeTVar myStreamId $
            newConcurrency sessionRole Bidirectional $
                limMaxStreamsBidi serverParams
        writeTVar myUniStreamId $
            newConcurrency sessionRole Unidirectional $
                limMaxStreamsUni serverParams
        writeTVar flowTx $ newTxFlow $ limMaxData serverParams
        void $ flushTQueue sendStreamQ
        writeTVar sendStreamQBytes 0
        writeTVar sendStreamQFull False
        return strms
    writeIORef peerLimits serverParams
    writeIORef flowRx $ newRxFlow $ limMaxData sessionMyLimits
    mapM_ dropReass strms
    writeIORef reassCostTotal 0

delStream :: HasSession c => c -> Stream -> IO ()
delStream (toSession -> Session{..}) strm = do
    atomically $ modifyTVar' streamTable $ deleteStream $ streamId strm
    dropReass strm

----------------------------------------------------------------

-- | Taking a stream the application is done with out of the table, and
--   answering with what its window is owed back and whether anything is
--   kept of it.
--
-- A frame that arrives for a stream no longer in the table is dropped, but
-- the peer spent its window on it all the same.  What has been seen by now
-- is owed back here; what arrives after is owed by what is kept, which also
-- holds it to the limits it was sent under.  Nothing is kept for a stream
-- the peer has finished, its final size known and accounted for, nor for
-- one we only send on.
--
-- One transaction, and 'noteRxArrival' another, so that a frame is seen
-- either before the stream leaves the table, and counted in what is owed
-- here, or after, and counted in what is kept.  Done in steps, a frame
-- arriving in between was counted in neither, and a FIN lost that way left
-- the stream kept for good.
departStream :: HasSession c => c -> Stream -> IO (Int64, Bool)
departStream conn strm = do
    -- The application's own, which only it moves.
    consumed <- getRxConsumed strm
    lim <- getRxMaxStreamData strm
    dropReass strm
    atomically $ do
        modifyTVar' (streamTable (toSession conn)) $ deleteStream sid
        owed <- takeRxOwedSTM strm consumed
        RxBounds{..} <- getRxBoundsSTM strm
        let kept = not sendOnly && isNothing rxFinal
        when kept $
            modifyTVar' (departedStreams (toSession conn)) $
                IntMap.insert sid $
                    Departed rxHighest lim
        return (owed, kept)
  where
    sid = streamId strm
    sendOnly
        | sessionIsClient conn = isClientInitiatedUnidirectional sid
        | otherwise = isServerInitiatedUnidirectional sid

-- | Where a STREAM or RESET_STREAM frame lands, with what it counts there.
data Arrival
    = -- | A stream in the table, with how far the frame takes it
      ArrivedLive Stream (Either FinalSizeProblem Int64)
    | -- | A stream the application has closed and the peer has not finished:
      --   how far the frame takes it and whether it has ended now, or the
      --   transport error the stream would have refused it with
      ArrivedDeparted (Either (TransportError, ReasonPhrase) (Int64, Bool))
    | -- | Neither: a stream to open, or one closed and done with
      ArrivedNowhere

-- | Finding the stream a frame reaching @end@ is for and noting the frame
--   there, as one transaction against 'departStream'.
--
-- For a stream the application has closed, as for a live one, what moves is
-- how far the frame takes it past what has been seen, which the connection
-- counts as received and, nobody being left to read it, as consumed too.
-- A copy of what was seen moves nothing.  @unread@ says nobody will read
-- what moves on a live stream either, the tail a RESET_STREAM gives up: it
-- is counted as credited here, or 'departStream' could credit it again.
noteRxArrival
    :: HasSession c => c -> StreamId -> Int64 -> Bool -> Bool -> IO Arrival
noteRxArrival (toSession -> Session{..}) sid end fin unread = atomically $ do
    found <- lookupStream sid <$> readTVar streamTable
    case found of
        Just strm -> do
            r <- noteRxFrameSTM strm end fin
            case r of
                Right n | unread -> addRxCreditedSTM strm n
                _ -> return ()
            return $ ArrivedLive strm r
        Nothing -> do
            tbl <- readTVar departedStreams
            case IntMap.lookup sid tbl of
                Nothing -> return ArrivedNowhere
                Just d -> do
                    let (tbl', r) = note tbl d
                    writeTVar departedStreams tbl'
                    return $ ArrivedDeparted r
  where
    note tbl d@Departed{..}
        -- FLOW CONTROL: MAX_STREAM_DATA: recv: rejecting if over my limit
        | end > depLimit =
            (tbl, Left (FlowControlError, "Flow control error for a closed stream"))
        -- RFC 9000 Sec 4.5: "even after a stream is closed".
        | fin && end < depHighest =
            (tbl, Left (FinalSizeError, "a final size below what the stream has reached"))
        | fin = (IntMap.delete sid tbl, Right (end - depHighest, True))
        | otherwise =
            ( IntMap.insert sid d{depHighest = max depHighest end} tbl
            , Right (max 0 (end - depHighest), False)
            )

initialRxMaxStreamData :: HasSession c => c -> StreamId -> Int64
initialRxMaxStreamData conn sid
    | sessionIsClient conn = clientInitial sid params
    | otherwise = serverInitial sid params
  where
    params = sessionMyLimits (toSession conn)

clientInitial :: StreamId -> Limits -> Int64
clientInitial sid params
    | isClientInitiatedBidirectional sid = limMaxStreamDataBidiLocal params
    | isServerInitiatedBidirectional sid = limMaxStreamDataBidiRemote params
    -- intentionally not using isServerInitiatedUnidirectional
    | otherwise = limMaxStreamDataUni params

serverInitial :: StreamId -> Limits -> Int64
serverInitial sid params
    | isServerInitiatedBidirectional sid = limMaxStreamDataBidiLocal params
    | isClientInitiatedBidirectional sid = limMaxStreamDataBidiRemote params
    -- intentionally not using isClientInitiatedUnidirectional
    | otherwise = limMaxStreamDataUni params

-- | Where the next STREAM frame of a stream starts when its data comes in
--   order, as in QMux: right after what has arrived.  'Nothing' for a
--   stream not open, nor closed and waited on.
nextRxOffset :: HasSession c => c -> StreamId -> IO (Maybe Int64)
nextRxOffset (toSession -> Session{..}) sid = atomically $ do
    found <- lookupStream sid <$> readTVar streamTable
    case found of
        Just strm -> Just . rxHighest <$> getRxBoundsSTM strm
        Nothing -> fmap depHighest . IntMap.lookup sid <$> readTVar departedStreams
