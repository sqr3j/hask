-- file: b6.hs
-- Tue Nov 24 11:21:44 CET 2026
-- intent ASCII85Decode Filter
-- Note: whole chunks only, no partial chunks

import Data.Bits ((.&.), shiftR)
import Data.List (unfoldr)
import Data.Word (Word8)
import Data.Char (ord)

decode :: String -> [Word8]

decode (c1:c2:c3:c4:c5:xs) = b1 : b2 : b3 : b4 : decode xs
 where
  [b1, b2, b3, b4] = convert [ord c - 33 | c <- [c1, c2, c3, c4, c5]]
decode _ = []

convert :: [Int] -> [Word8]
convert cs@[c1, c2, c3, c4, c5] | maximum cs < 85 && minimum cs >= 0 = bs
 where
  val = foldl f 0 cs
  bs@[b1, b2, b3, b4] = [fromIntegral (val `shiftR` 24), 
              fromIntegral ((val `shiftR` 16) .&. 0xff),
              fromIntegral ((val `shiftR` 8) .&. 0xff),
              fromIntegral ( val .&. 0xff)
             ] 
  f a x = a * 85 + x 

dump = foldl f 0 [1..3]
 where
  --f a x = (a + x) * 10
  f a x = a * 10 + x

--b1 = a3 + 4 where a3 = 8

countdown n = unfoldr (\x -> if x == 0 then Nothing else Just (x, x - 1)) n
count n = unfoldr (\x -> if x == 0 then Nothing else Just (x .&. 0xFF, x `shiftR` 8)) n

--ghci> count 501
--[245,1]
-- problems it's in reversed order, it's 2 numbers instead of 4, need to append zeros
-- fromIntegral 1399 :: Word8 == 119

--ghci> decode "5sdq,"
--[65,66,67,68]
test1 = decode "5sdq,"



