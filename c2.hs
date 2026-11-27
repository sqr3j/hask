-- file: c2.hs
-- Fri Nov 27 10:02:14 CET 2026
-- ascii85 decode; with partial support

import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word32)
import Data.Bits (shiftR, (.&.), Bits)
import Numeric (showHex)

start xs = bs
 where 
  as = decode xs
  bs = [ showHex a "" | a <- as ]

-- input characters (text) -> bytes
decode :: [Char] -> [Int]
decode [] = []
decode ('z':xs) = [0,0,0,0] ++ decode xs
--decode (a:b:c:d:e:xs) = [1]
decode xs = bs ++ decode rest
 where
  (ys, rest) = splitAt 5 xs
  bs = partial ys 

-- partial
partial :: [Char] -> [Int]

-- 1 byte is encoded with 2 characters
partial [c1, c2] = take 1 bs
 where
  as = [c1, c2, 'u', 'u', 'u']
  bs = doFull as

-- 2 bytes is encoded with 3 characters
partial [c1, c2, c3] = take 2 bs
 where
  as = [c1, c2, c3, 'u', 'u']
  bs = doFull as

-- 3 bytes is encoded with 4 characters
partial [c1, c2, c3, c4] = take 3 bs
 where
  as = [c1, c2, c3, c4, 'u']
  bs = doFull as

partial [c1, c2, c3, c4, c5] = bs
 where
  as = [c1, c2, c3, c4, c5]
  bs = doFull as

doFull = convert . full 

-- characters should be in the range: '!' - 'u' (33 - 117)
full :: [Char] -> Int
full cs@[c1, c2, c3, c4, c5] | max < 85 && min >= 0 = val
 where
  as = [ord c | c <- cs]
  bs = [a - 33 | a <- as]
  val = foldl' f 0 bs
  f a x = a * 85 + x
  max = maximum bs
  min = minimum bs
  --xx :: Word32 = fromIntegral val

-- fromIntegral :: (Integral a, Num b) => a -> b

-- receive 4 bytes
-- <= maxBound::Word32
convert :: (Ord a, Bits a, Num a) => a -> [a]

convert 0 = [0, 0, 0, 0]
convert val | val < 4294967296 && val > 0 = bs
 where
  bs = [
   (val `shiftR` 24) .&. 0xff,
   (val `shiftR` 16) .&. 0xff,
   (val `shiftR` 8) .&. 0xff,
   val .&. 0xff]
 






  