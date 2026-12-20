import           Control.Monad
import           Crypto.RFC1751
import           Data.Bits
import           Data.ByteString       (ByteString)
import qualified Data.ByteString       as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Data.Word
import           Numeric
import           Test.Hspec
import           Test.Hspec.QuickCheck
import           Test.Hspec.Runner     (configQuickCheckMaxSuccess,
                                        defaultConfig, hspecWith)

type TestVector = (ByteString, String)

-- | The suite. A property runs 10 cases, not the 100 of QuickCheck, unless
-- the command line says otherwise (@--qc-max-success@): the edges that more
-- cases would meet by chance are examples of their own.
main :: IO ()
main =
    hspecWith defaultConfig {configQuickCheckMaxSuccess = Just 10} $ do
        describe "codec unit tests" $ do
            it "encodes keys" (forM_ vectors encodeTest)
            it "decodes keys" (forM_ vectors decodeTest)
            it "encodes lowercase keys" (forM_ vectorsLC encodeTest)
            it "decodes bad checksums" (forM_ badChecksumVectors badChecksum)
            it "decodes not in dictionary" (forM_ notDictVectors notDict)
            it "takes the first and the last word of the dictionary" $ do
                let zeros = BS.replicate 16 0
                    ones = BS.replicate 16 0xff
                (mnemonicToKey =<< keyToMnemonic zeros) `shouldBe` Just zeros
                (mnemonicToKey =<< keyToMnemonic ones) `shouldBe` Just ones
                fmap (take 5 . words) (keyToMnemonic zeros)
                    `shouldBe` Just (replicate 5 "A")
                fmap (take 5 . words) (keyToMnemonic ones)
                    `shouldBe` Just (replicate 5 "YOKE")
            it "refuses a key that is not of 16 bytes" $
                forM_ [0, 8, 15, 17] $ \n ->
                    keyToMnemonic (BS.replicate n 1) `shouldBe` Nothing
            it "refuses a sentence that is not of 12 words" $ do
                let sentence =
                        "RASH BUSH MILK LOOK BAD BRIM AVID GAFF BAIT ROT POD LOVE"
                mnemonicToKey (unwords (init (words sentence)))
                    `shouldBe` Nothing
                -- its last word again: a thirteenth word that keeps the
                -- checksum, which the six words of a half do not see
                mnemonicToKey (sentence ++ " LOVE") `shouldBe` Nothing
                mnemonicToKey "" `shouldBe` Nothing
        describe "codec property tests" $ do
            prop "encode/decode keys" decodeEncode
            prop "encode/decode double 64-bit keys" doubleWord64

badChecksumVectors :: [String]
badChecksumVectors =
    [ "RASH BUSH MILK LOOK BAD A AVID GAFF BAIT ROT POD LOVE"
    , "TAB BORE DUNK SURE COVE NORM PRY IF JOE MYRA GWEN TENT"
    , "BORN ROLL LOVE BEAR AGEE IFFY CUTS MASK MOOD FOWL ROME MIT"
    ]

badChecksum :: String -> Expectation
badChecksum s = mnemonicToKey s `shouldSatisfy` isNothing

notDictVectors :: [String]
notDictVectors =
    [ "PHON MEMO HOP NELL RET DEAF HURT YAWN FLAG MILE LEO LESK"
    , "JAG SUCH PER HASH FULL PHON DAN THEY CAIN BOND LEFT COCA"
    , "TENT TIER LIEU ROD URGE BOWL PATK HOOK FLEW ELY MAN OAK"
    , "TIE OLDY FEEL DOCK EWE PA EMIT HAVE HIS TOTE SWAN KTUH"
    ]

notDict :: String -> Expectation
notDict s = mnemonicToKey s `shouldSatisfy` isNothing

integerToBS :: Integer -> ByteString
integerToBS 0 = BS.pack [0]
integerToBS i
    | i > 0     = BS.pack $ reverse $ unfoldr f i
    | otherwise = error "integerToBS not defined for negative values"
  where
    f 0 = Nothing
    f x = Just (fromInteger x :: Word8, x `shiftR` 8)

hexToBS :: String -> ByteString
hexToBS str
    | null str  = BS.empty
    | otherwise = BS.append z2 r2
  where
    (z,r) = span (== '0') $ filter (/= ' ') str
    z2    = BS.replicate (fromIntegral $ length z `div` 2) 0
    r1    = readHex r
    r2 | null r    = BS.empty
       | otherwise = case r1 of
           (n, _) : _ -> integerToBS n
           []         -> error "cannot read hex"

vectors :: [TestVector]
vectors =
  [ ( hexToBS "CCAC 2AED 5910 56BE 4F90 FD44 1C53 4766"
    , "RASH BUSH MILK LOOK BAD BRIM AVID GAFF BAIT ROT POD LOVE"
    )
  , ( hexToBS "EFF8 1F9B FBC6 5350 920C DD74 16DE 8009"
    , "TROD MUTE TAIL WARM CHAR KONG HAAG CITY BORE O TEAL AWL"
    )
  ]

vectorsLC :: [TestVector]
vectorsLC =
  [ ( hexToBS "ccac 2aed 5910 56be 4f90 fd44 1c53 4766"
    , "rash bush milk look bad brim avid gaff bait rot pod love"
    )
  , ( hexToBS "eff8 1f9b fbc6 5350 920c dd74 16de 8009"
    , "trod mute tail warm char kong haag city bore o teal awl"
    )
  ]

encodeTest :: TestVector -> Expectation
encodeTest (bs, m) = mnemonicToKey m `shouldBe` Just bs

decodeTest :: TestVector -> Expectation
decodeTest (bs, hk) =
    map toLower <$> keyToMnemonic bs `shouldBe` Just (map toLower hk)

decodeEncode :: (Word64, Word64) -> Bool
decodeEncode (w1, w2) = (mnemonicToKey =<< keyToMnemonic bs) == Just bs
  where
    bs = encode w1 `BS.append` encode w2

doubleWord64 :: Word64 -> Bool
doubleWord64 w =
    maybe False (uncurry (==) . splitAt 6 . words) (keyToMnemonic bs)
  where
    bs = encode w `BS.append` encode w

-- | 8 bytes of a value, big-endian.
encode :: Word64 -> ByteString
encode w = BS.pack [fromIntegral (w `shiftR` n) | n <- [56,48..0]]
