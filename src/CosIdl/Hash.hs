-- | Canonical 128-bit SHA-256 schema and image digest (first 16 bytes, LE).
module CosIdl.Hash
    ( schemaHash128
    ) where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word32, Word64, Word8)

sha256K :: [Word32]
sha256K =
    [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
    , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
    , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
    , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
    , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
    , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
    , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
    , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
    ]

initState :: [Word32]
initState =
    [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
    , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
    ]

beWord32 :: [Word8] -> Word32
beWord32 [b0, b1, b2, b3] =
    (fromIntegral b0 `shiftL` 24)
        .|. (fromIntegral b1 `shiftL` 16)
        .|. (fromIntegral b2 `shiftL` 8)
        .|. fromIntegral b3
beWord32 _ = error "beWord32: expected 4 bytes"

word32ToBE :: Word32 -> [Word8]
word32ToBE w =
    [ fromIntegral (w `shiftR` 24)
    , fromIntegral (w `shiftR` 16)
    , fromIntegral (w `shiftR` 8)
    , fromIntegral w
    ]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t

expandSchedule :: [Word32] -> [Word32]
expandSchedule w0 = go (16 :: Int) (reverse w0)
  where
    go 64 acc = reverse acc
    go i acc =
        let w15 = acc !! 14
            w2 = acc !! 1
            w16 = acc !! 15
            w7 = acc !! 6
            s0 = rotateR w15 7 `xor` rotateR w15 18 `xor` (w15 `shiftR` 3)
            s1 = rotateR w2 17 `xor` rotateR w2 19 `xor` (w2 `shiftR` 10)
            next = w16 + s0 + w7 + s1
         in go (i + 1) (next : acc)

compressBlock :: [Word32] -> [Word8] -> [Word32]
compressBlock state block =
    let w = expandSchedule (map beWord32 (chunksOf 4 block))
        step [a, b, c, d, e, f, g, h] (k, wi) =
            let s1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
                ch = (e .&. f) `xor` (complement e .&. g)
                temp1 = h + s1 + ch + k + wi
                s0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
                maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
                temp2 = s0 + maj
             in [temp1 + temp2, a, b, c, d + temp1, e, f, g]
        step _ _ = error "compressBlock: invalid state"
        next = foldl' step state (zip sha256K w)
     in zipWith (+) state next

padMessage :: ByteString -> [[Word8]]
padMessage bs =
    let bytes = BS.unpack bs
        bitLen = fromIntegral (BS.length bs) * 8 :: Word64
        lenBytes =
            [ fromIntegral (bitLen `shiftR` s)
            | s <- [56, 48, 40, 32, 24, 16, 8, 0]
            ]
        withOne = bytes ++ [0x80]
        zeroCount = (56 - (length withOne `mod` 64)) `mod` 64
        padded = withOne ++ replicate zeroCount 0 ++ lenBytes
     in chunksOf 64 padded

-- | Computes SHA-256 over @bs@ and returns the first 128 bits as a
-- little-endian unsigned 128-bit 'Integer'.
schemaHash128 :: ByteString -> Integer
schemaHash128 bs =
    let finalState = foldl' compressBlock initState (padMessage bs)
        first16 = concatMap word32ToBE (take 4 finalState)
     in foldr (\b acc -> (acc `shiftL` 8) .|. fromIntegral b) 0 first16
