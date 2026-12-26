{-# LANGUAGE OverloadedStrings #-}

module ReassSpec where

import Data.ByteString qualified as BS
import Data.IORef
import Data.Int (Int64)
import Network.Socket (SockAddr (..))
import Test.Hspec

import Network.QMux.DatagramQ
import Network.QMux.Session.Types
import Network.QMux.Stream
import Network.QMux.Types (Frame)
import Network.QMux.Types.Role
import Network.QMux.Types.Time

spec :: Spec
spec = do
    describe "putRxStreamData" $ do
        it "refuses to hold a stream past twice its window, fragments charged" $ do
            strm <- scratchStream
            let put n = putRxStreamData strm $ RxStreamData "x" (n * 2 + 1) 1 False
            -- Odd offsets: none adjacent to another, none deliverable.
            held <- mapM put [1 .. scatteredMax]
            map isReassembled held `shouldSatisfy` and
            put (scatteredMax + 1) `shouldReturn` TooFragmented
        it "holds a whole window behind a gap in full-sized frames" $ do
            strm <- scratchStream
            let frames = [1, 3 .. scratchWindow `div` 1200 - 1]
            answers <- mapM (\i -> putFrag strm (i * 1200) (i * 1200 + 1200) False) frames
            answers `shouldSatisfy` all (== Reassembled 1200)
        it "charges nothing once all is delivered" $ do
            strm <- scratchStream
            mapM_ (\i -> putFrag strm (i * 100) (i * 100 + 100) False) [1 .. 2048]
            putFrag strm 0 100 False `shouldReturn` Reassembled 100
            readIORef (reassCostTotal $ streamSession strm) `shouldReturn` 0
        it "forgets what a stream held once it is gone" $ do
            strm <- scratchStream
            let sess = streamSession strm
            mapM_ (\i -> putFrag strm (i * 2 + 1) (i * 2 + 2) False) [1 .. 100]
            readIORef (reassCostTotal sess) `shouldReturn` 100 * (reassFragmentCost + 1)
            dropReass strm
            readIORef (reassCostTotal sess) `shouldReturn` 0
            putFrag strm 1001 1002 False `shouldReturn` Reassembled 1
            readIORef (reassCostTotal sess) `shouldReturn` 0
        it "refuses to hold the streams of a session past twice its window" $ do
            sess <- scratchSession
            let streams = sessionWindow `div` scratchWindow + 1
                fill sid = do
                    strm <- newStream sess sid scratchWindow scratchWindow
                    mapM
                        (\n -> putRxStreamData strm $ RxStreamData "x" (n * 2 + 1) 1 False)
                        [1 .. scatteredMax]
            answers <- concat <$> mapM fill [0, 4 .. (streams - 1) * 4]
            total <- readIORef (reassCostTotal sess)
            total `shouldSatisfy` (<= reassWindowFactor * fromIntegral sessionWindow)
            filter (== TooFragmented) answers `shouldSatisfy` (not . null)
            strm <- newStream sess 1000 scratchWindow scratchWindow
            putFrag strm 0 10 False `shouldReturn` Reassembled 10

octets :: Int64 -> Int64 -> BS.ByteString
octets s e = BS.pack $ map fromIntegral [s .. e - 1]

putFrag :: Stream -> Int64 -> Int64 -> Bool -> IO FlowCntl
putFrag strm s e fin =
    putRxStreamData strm $ RxStreamData (octets s e) s (fromIntegral (e - s)) fin

isReassembled :: FlowCntl -> Bool
isReassembled (Reassembled _) = True
isReassembled _ = False

scratchWindow :: Int64
scratchWindow = 1000000

sessionWindow :: Int64
sessionWindow = 16000000

-- | How many scattered one-octet fragments a scratch stream may hold.
scatteredMax :: Int64
scatteredMax =
    fromIntegral $
        reassWindowFactor * fromIntegral scratchWindow `div` (reassFragmentCost + 1)

scratchStream :: IO Stream
scratchStream = do
    sess <- scratchSession
    newStream sess 0 scratchWindow scratchWindow

-- | A session whose transport does nothing: only its streams are used.
scratchSession :: IO Session
scratchSession = scratchSessionWith $ \_ -> return ()

-- | One which gives the control frames it would send to the action.
scratchSessionWith :: ([Frame] -> IO ()) -> IO Session
scratchSessionWith sendCtl = do
    dq <- newDatagramQ
    newSession Server limits dq transport hooks
  where
    limits = Limits sessionWindow scratchWindow scratchWindow scratchWindow 100 100
    hooks = StreamHooks (\_ _ -> return ()) (\_ _ _ -> return ())
    transport =
        Transport
            { tSendControl = sendCtl
            , tSendDatagram = \_ -> return ()
            , tIsClosed = return False
            , tKeepAlive = id
            , tAbort = \_ _ -> return ()
            , tPing = return ()
            , tSetNormalClose = \_ -> return ()
            , tSockAddrs = return (SockAddrUnix "", SockAddrUnix "")
            , tProbeTimeout = return (Microseconds 1000000)
            }
