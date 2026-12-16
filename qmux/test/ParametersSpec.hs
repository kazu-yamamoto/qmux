{-# LANGUAGE OverloadedStrings #-}

module ParametersSpec where

import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Test.Hspec

import Network.QMux.Parameters
import Network.QMux.Session.Types (Limits (..))
import Network.QMux.Types

-- | A parameter: its key, its length and its value.
param :: BS.ByteString -> BS.ByteString -> BS.ByteString
param k v = k <> BS.singleton (fromIntegral $ BS.length v) <> v

spec :: Spec
spec = decodeSpec >> lowersSpec

decodeSpec :: Spec
decodeSpec = describe "decodeTransportParameters" $ do
    it "gives back what was encoded" $ do
        let tp =
                defaultTransportParameters
                    { tpMaxRecordSize = 65536
                    , tpMaxDatagramFrameSize = 1200
                    }
        decodeTransportParameters (encodeTransportParameters tp) `shouldBe` Right tp
    it "takes what is left out from the defaults" $
        decodeTransportParameters (param "\x04" "\x44\x00")
            `shouldBe` Right
                peerDefaultTransportParameters
                    { tpLimits = (tpLimits peerDefaultTransportParameters){limMaxData = 1024}
                    }
    it "ignores a parameter it does not know" $
        decodeTransportParameters (param "\x40\x99" "xyz")
            `shouldBe` Right peerDefaultTransportParameters
    it "refuses the parameters QMux prohibits" $
        mapM_
            (\k -> isLeft (decodeTransportParameters $ param k "\x01") `shouldBe` True)
            ["\x00", "\x02", "\x03", "\x0a", "\x0b", "\x0c", "\x0d", "\x0e", "\x0f", "\x10"]
    it "refuses max_record_size below the default" $
        isLeft
            (decodeTransportParameters $ param "\xc5\x71\xc5\x94\x29\xcd\x08\x45" "\x7f\xfd")
            `shouldBe` True
    it "refuses a parameter given twice" $
        isLeft (decodeTransportParameters $ param "\x04" "\x01" <> param "\x04" "\x02")
            `shouldBe` True
    it "refuses a parameter cut short" $
        isLeft (decodeTransportParameters $ BS.init $ param "\x04" "\x44\x00")
            `shouldBe` True
    it "refuses too many streams" $
        isLeft
            (decodeTransportParameters $ param "\x08" "\xd0\x00\x00\x00\x00\x00\x00\x01")
            `shouldBe` True
    it "keeps the idle timeout" $
        fmap tpMaxIdleTimeout (decodeTransportParameters $ param "\x01" "\x40\x64")
            `shouldBe` Right (Milliseconds 100)

lowersSpec :: Spec
lowersSpec = describe "lowers0RTTLimits" $ do
    let tp = defaultTransportParameters{tpMaxRecordSize = 65536}
    it "takes a smaller max_record_size as lower" $
        lowers0RTTLimits tp tp{tpMaxRecordSize = 16382} `shouldBe` True
    it "takes the same or larger as not lower" $ do
        lowers0RTTLimits tp tp `shouldBe` False
        lowers0RTTLimits tp tp{tpMaxRecordSize = 100000} `shouldBe` False
