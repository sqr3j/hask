-- file: f3.hs
-- Fri Dec  4 13:07:30 CET 2026
-- intent: combine f1 and f2

import Data.Bits (shiftL, Bits)
import Data.Char (ord, chr, digitToInt)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Text.Printf (printf)
import Numeric (readInt)

data Command = E Int | Inc deriving Show
-- emit code
-- increase width

data T = T {
  prefix :: [Int],
  entry :: Int,
  entries :: Map.Map [Int] Int,
  out :: [Command]
} deriving Show

----------
-- Thu Dec  3 13:40:06 CET 2026
------------
data Enc = Enc {
  width :: Int, -- encoder default width is 9
  output :: [[Char]] -- codes
} deriving Show

start xs = b
 where
  a = go2 xs
  b = encAsc a

-----
-- set leftover bits to zero in the last chunk
--comp :: [a] -> [a]
comp bs@[b1, b2, b3, b4, b5, b6, b7, b8] = bs
comp bs@[b1, b2, b3, b4, b5, b6, b7] = bs ++ "0"
comp bs@[b1, b2, b3, b4, b5, b6] = bs ++ "00"
comp bs@[b1, b2, b3, b4, b5] = bs ++ "000"
comp bs@[b1, b2, b3, b4] = bs ++ "0000"
comp bs@[b1, b2, b3] = bs ++ "00000"
comp bs@[b1, b2] = bs ++ "000000"
comp bs@[b1] = bs ++ "0000000"

--go2 xs = (ps, ts, values)
go2 xs = values
 where
  T a b c ds = go' xs
  ds' = E 256:ds
  ds'' = ds' ++ [E 257] -- start and EOD
  bs = foldl' funcEncoder (Enc 9 []) ds''
  cs = output bs
  ps = concat cs
  ts = chunksOf 8 ps
  tts = [comp t | t <- ts]
  values = [ readValue z | z <- tts]

readValue xs = value
 where
 [(value, "")] = readInt 2 (`elem` "01") digitToInt xs

formatter  9 = "%09b"
formatter 10 = "%010b"
formatter 11 = "%011b"
formatter 12 = "%012b"

funcEncoder :: Enc -> Command -> Enc
funcEncoder x Inc = Enc (w + 1) d 
 where
  w = width x
  d = output x

funcEncoder x (E value) = Enc w (d ++ [c]) 
 where
  w = width x
  d = output x 
  --c = printf "%09b" value
  c = printf (formatter w) value

--go' [] = []
go' (x:xs) = T a b c mcd
 where
  acc = T [ord x] 258 Map.empty [] -- start WordCode 256; change to 258 for pdf
  T a b c d = foldl' func acc [ord a | a <- xs]
  v = extract a c
  mcd = d ++ [E v] -- commands


func :: T -> Int -> T
func acc index = acc'
 where
  pref = prefix acc
  map = entries acc
  next = entry acc
  cmd = out acc
  pref' = pref ++ [index]
--  exists = Map.member pref' map
  exists = check pref' map
  acc' = case exists of -- Prefix + Char exists in the dictionary
   True -> T pref' next map cmd
   _ -> T [index] (next + 1) map' mcd'
  map' = Map.insert pref' next map
--  v = map Map.! pref
  v = extract pref map
  mcd = cmd ++ [E v]
  mcd' = inserted next mcd

------------------------
-- inserted into the dictionary / created
inserted :: (Eq a, Num a) => a -> [Command] -> [Command]
-- inserted 257 x = x ++ [Inc] -- test:
-- inserted 257 x = x ++ [Inc]
-- inserted 258 x = x ++ [Inc]
inserted 511 x = x ++ [Inc]
inserted 1023 x = x ++ [Inc]
inserted 2047 x = x ++ [Inc]
inserted 4095 x =  x ++ [Inc]
inserted _ commands = commands
-------------

check :: [Int] -> Map.Map [Int] Int -> Bool
check [x] _ | x < 256 = True
check x dict = Map.member x dict

extract :: [Int] -> Map.Map [Int] Int -> Int
extract [x] _ | x < 256 = x
extract x dict = dict Map.! x

-------------------- end of f2.hs -------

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


