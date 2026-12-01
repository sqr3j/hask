-- file c4.hs
-- Mon Nov 30 12:06:18 CET 2026
-- intent: convert byte stream into codes

import Data.Bits ((.&.), shiftL)
import Data.List (foldl')

-- convert a byte into bits, high-order bit first

-- byteToBits :: Int -> [Bool]
byteToBits x | x < 256 && x >= 0 = cs
 where
  mx = shiftL (1 :: Int)
  as = map mx [7,6..0]
  bs = [ a .&. x == 0 | a <- as]
  cs = [ if b then 0 else 1 | b <- bs]

convert :: Num a => [Int] -> [a]
convert [] = []
convert (x:xs) = byteToBits x ++ convert xs

--bitsToCode
-- splitAt :: Int -> [a] -> ([a], [a])

xy = byteToBits

bitsToCode xs | len >= 9 = foldl' f 0 xs
 where
  len = length xs
  f a x = a * 2 + x

-- entry created
created x | x < 256 = error "negative entry"
created x | x < 512 = 9
created x | x < 1024 = 10
created x | x < 2048 = 11
created x | x < 4096 = 12

-- reads the bit stream
xyzread _ [] = []
xyzread entry xs | len >= 9 = code : xyzread (entry + 1) rest
 where
  index = created entry
  (before, rest) = splitAt index xs
  len = length before
  code = bitsToCode before

xyzread _ _ = []

--start :: [Int]
start xs = output
 where
  --input = [0x80, 0x0B, 0x60, 0x50, 0x22, 0x0C, 0x0C, 0x85, 0x01]
  bit_stream = convert xs
  output = xyzread 257 bit_stream
