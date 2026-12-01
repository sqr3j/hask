-- file: c3.hs (copy of c2.hs)
-- Fri Nov 27 10:02:14 CET 2026
-- intent: test with data

import Data.Char (ord)
import Data.List (foldl')
import Data.Word (Word8, Word32)
import Data.Bits (shiftR, (.&.), Bits)
import Numeric (showHex)

abc = "abc\
   \xyz\
 \AAA"

abc1 = " \   
\AAAA\
\BBB"

input = "\
\J..)6T`?p&<!J9%_[umg\"B7/Z7KNXbN'S+,*Q/&\"OLT'FLIDK#!n`$\"<Atdi`\\Vn%\
\b%)&'cA*VnK\\CJY(sF>c!Jnl@RM]WM;jjH6Gnc75idkL5]+cPZKEBPWdR>FF(kj1_\
\R%W_d&/jS!;iuad7h?[L-F$+]]0A3Ck*$I0KZ?;<)CJtqi65XbVc3\\n5ua:Q/=0$W\
\<#N3U;H,MQKqfg1?:lUpR;6oN[C2E4ZNr8Udn.'p+?#X+1>0Kuk$bCDF/(3fL5]Oq\
\)^kJZ!C2H1'TO]Rl?Q:&'<5&iP!$Rq;BXRecDN[IJB`,)o8XJOSJ9sDS]hQ;Rj@!N\
\D)bD_q&C\\g:inYC%)&u#:u,M6Bm%IY!Kb1+\":aAa'S`ViJglLb8<W9k6Yl\\\\0McJQ\
\kDeLWdPN?9A'jX*al>iG1p&i;eVoK&juJHs9%;Xomop\"5KatWRT\"JQ#qYuL,JD?M$\
\0QP)lKn06l1apKDC@\\qJ4B!!(5m+j.7F790m(Vj8l8Q:_CZ(Gm1%X\\N1&u!FKHMB\
\"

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
 






  