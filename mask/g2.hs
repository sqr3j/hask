-- file: g2.hs
-- Tue  8 Dec 2026 13:44:50 CET
-- intent ascii85 encode
-- usage: partial [1, 2, 0x20, 0x40]

import Data.Bits (shiftL)
import Data.Char (chr)

-- produces 5 ASCII characters for every 4 bytes of binary data

-- xyz :: (GHC.Internal.Bits.Bits a, Num a) => (a, a, a, a) -> a
full :: (Int, Int, Int, Int) -> [Char]
full (b1, b2, b3, b4) 
 | b1 < 256 && b2 < 256 && b3 < 256 && b4 < 256 = res
 where
  a = shiftL b1 24
  b = shiftL b2 16
  c = shiftL b3 8
  d = b4
  e = a + b + c + d
  (a1, d5) = divMod e 85
  (a2, d4) = divMod a1 85
  (a3, d3) = divMod a2 85
  (d1, d2) = divMod a3 85
  res = [chr m | m <- [d1 + 33, d2 + 33, d3 + 33, d4 + 33, d5 + 33]]

partial [x1] = take 2 a
 where
  a = full (x1, 0, 0, 0)

partial [x1, x2] = take 3 a
 where
  a = full (x1, x2, 0, 0)

partial [x1, x2, x3] = take 4 a
 where
  a = full (x1, x2, x3, 0)

partial [x1, x2, x3, x4] = a
 where
  a = full (x1, x2, x3, x4)
  
