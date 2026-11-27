-- file: b7.hs
-- Wed Nov 25 10:31:55 CET 2026
-- intent: testing

import Data.Word (Word8, Word16)

x1 = "abc\
      \xyz\
 \cda"

-- fromIntegral :: (Integral a, Num b) => a -> b
convert :: [Int] -> [Word16]
convert [c1, c2] = bs
 where
  bs@[b1, b2] = [fromIntegral c1, fromIntegral c2]