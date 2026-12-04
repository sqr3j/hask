-- file: f1.hs
-- Thu Dec  3 08:53:20 CET 2026
-- intent: the big intent is to go from text through LZW to ascii85
-- usage:
-- to convert bytes to ascii85 use part
-- part [1,2,3,4]
-- encAsc bytes

import Data.Bits (shiftL, Bits)
import Data.Char (chr)


-- Thu Dec  3 10:50:07 CET 2026
-- continue into lzw

encAsc xs = cs
 where
  as = chunksOf 4 xs
  bs = [part chunk | chunk <- as]
  cs = concat bs

-- bytes -> chars
-- go :: [Int] -> [Char]

go :: (Bits f, Integral f) => (f, f, f, f) -> (f, f, f, f, f, f)
go (b1, b2, b3, b4) = (sum1, c1, c2, c3, c4, c5)
 where
  a = shiftL b1 24
  b = shiftL b2 16
  c = shiftL b3 8
  d = b4
  sum1 = sum [a, b, c, d]
  (c1c4, c5) = divMod sum1 85
  (c1c3, c4) = divMod c1c4 85
  (c1c2, c3) = divMod c1c3 85
  (c1, c2) = divMod c1c2 85

-- partial
part :: [Int] -> [Char]
part [b1] = take 2 b
 where
  (_, c1, c2, c3, c4, c5) = go (b1, 0, 0, 0)
  b = toAsc [c1, c2, c3, c4, c5]

part [b1, b2] = take 3 b
 where
  (_, c1, c2, c3, c4, c5) = go (b1, b2, 0, 0)
  b = toAsc [c1, c2, c3, c4, c5]

part [b1, b2, b3] = take 4 b
 where
  (_, c1, c2, c3, c4, c5) = go (b1, b2, b3, 0)
  b = toAsc [c1, c2, c3, c4, c5]

part [0, 0, 0, 0] = "z"
part [b1, b2, b3, b4] = b
 where
  (_, c1, c2, c3, c4, c5) = go (b1, b2, b3, b4)
  b = toAsc [c1, c2, c3, c4, c5]

-- the five bytes are converted to ascii characters
toAsc :: [Int] -> [Char]
toAsc cs = bs
 where
  as = [c + 33 | c <- cs]
  bs = [chr c | c <- as]
  
-- chunking

chunkWith :: ([a] -> ([a], [a])) -> [a] -> [[a]]
chunkWith _ [] = []
chunkWith f xs = let (h, t) = f xs
                 in h : chunkWith f t

chunksOf :: Int -> [a] -> [[a]]
chunksOf n = chunkWith (splitAt n)


