-- file: c1.hs
-- Thu Nov 26 09:50:02 CET 2026
-- intent: testing; partial ascii85 encode bytes partial group

import Data.Word (Word8, Word32)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.Char (chr, ord)

-- shiftL :: Bits a => a -> Int -> a

process [] = []

process (a:b:c:d:xs) = l : process xs
 where
  (l, r) = partial [a,b,c,d]

process xs = [l]
 where
  (l, r) = partial xs

partial [b1] = (take 2 b, b)
 where
  a = encode [b1, 0, 0, 0]
  b = toCharacters a

partial [b1, b2] = (take 3 b, b)
 where
  a = encode [b1, b2, 0, 0]
  b = toCharacters a

partial [b1, b2, b3] = (take 4 b, b)
 where
  a = encode [b1, b2, b3, 0]
  b = toCharacters a

partial [0, 0, 0, 0] = ("z", "z")

partial [b1, b2, b3, b4] = (b, b)
 where
  a = encode [b1, b2, b3, b4]
  b = toCharacters a

encode :: [Word8] -> Word32
encode [b1, b2, b3, b4] = a1 + a2 + a3 + a4
 where
  c1 = fromIntegral b1
  c2 = fromIntegral b2
  c3 = fromIntegral b3
  c4 = fromIntegral b4
  a1 = shiftL c1 24
  a2 = shiftL c2 16
  a3 = shiftL c3 8
  a4 = c4

t1 a = encode [0, 0, 0, a] -- this is incorrect way; append after a

convert :: Word32 -> [Int]
convert val = bs
 where 
  as = [
   (val `div` 85^4) `mod` 85,
   (val `div` 85^3) `mod` 85,
   (val `div` 85^2) `mod` 85,
   (val `div` 85) `mod` 85,
   val `mod` 85]
  bs = [ fromIntegral a | a <- as ]

toCharacters :: Word32 -> [Char]
toCharacters val = c
 where
  a = convert val
  b = [ x + 33 | x <- a ]
  c = [ chr x | x <- b ]

t2 x = toCharacters x

-- convert partial characters back to bytes
-- toBytes :: String -> ([Int], Int, [Char])
toBytes cs@[c1, c2, c3, c4, c5] | mx <= 85 && mn >= 0 = (bs, val, ds, bytes)
 where
  as = [ ord c | c <- cs ]
  bs = [ a - 33 | a <- as ]
  mx = maximum bs
  mn = minimum bs
  val = foldl (\ a x -> a * 85 + x) 0 bs
  bytes = [
   (val `shiftR` 24) .&. 0xff,
   (val `shiftR` 16) .&. 0xff,
   (val `shiftR` 8) .&. 0xff,
   val .&. 0xff]
  ds = t2 $ fromIntegral val

-- t4 [c1, c2] = toBytes [c1, c2, '!', '!', '!']
t4 [c1, c2] = toBytes [c1, c2, 'u', 'u', 'u']
t4 [c1, c2, c3] = toBytes [c1, c2, c3, 'u', 'u']
t4 [c1, c2, c3, c4] = toBytes [c1, c2, c3, c4, 'u']


