-- file: g3.hs
-- Wed  9 Dec 2026 11:38:33 CET
-- intent: combine g1 and g2 together
-- usage:

-- usage: test "BABAABRRRA"

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.List (foldl')
import Data.Char (ord, chr, digitToInt)
import Text.Printf (printf)
import Numeric (readInt)
import Data.Bits (shiftL)

data A = A {
  prefix :: [Int],
  mapping :: Map [Int] Int,
  key :: Int,
  result :: [B] --[Int]
} deriving Show

data B = C Int | Inc deriving Show

data E = E {
  width :: Int,
  bits :: String
} deriving Show

cad :: E -> B -> E
cad a Inc = E (w + 1) bs
 where
  w = width a
  bs = bits a

cad a (C code) = E w (bs ++ cs)
 where
  w = width a
  bs = bits a
  cs = printf (fmt w) code

fmt 9 =  "%09b"
fmt 10 = "%010b"
fmt 11 = "%011b"
fmt 12 = "%012b"

xyz :: A -> Int -> A
xyz a x = mx
 where
  p = prefix a
  p' = p ++ [x]
  d = mapping a
  k = key a
  r = result a
  r' = r ++ [C rp]
  r'' = inc k r'
  rp = resolve p d
  exists = d Map.!? p'
  d' = Map.insert p' k d
  mx = case exists of
   Just _ -> A p' d k r -- exists in the dictionary
   _ -> A [x] d' (k + 1) r''

--test :: [Char] -> A
test (x:xs) = (b', r')
 where
  ys = map ord xs
  acc = A [ord x] Map.empty 258 []
  b = foldl' xyz acc ys
  p = prefix b
  d = mapping b
  r = result b
  r' = r ++ [C rp]
  rp = resolve p d
  k = key b
  b' = A p (Map.fromList [([], k - 1)]) k []

t2 (bs, rs) = (w, k, d, e, es, fs)
 where
  a = C 256 : rs
  b = foldl' cad (E 9 "") a
  c = bits b
  w = width b
  d = chunksOf 8 c
  ds = takeWhile (\x -> length x == 8) d
  e = [readVal x | x <- ds]
  es = chunksOf 4 e
  fs = [partial x | x <- es]
  k = key bs

t3 (x:xs) = (w, k, es, fs)
 where
  a = test (x:xs)
  (w, k, d, e, es, fs) = t2 a  

readVal xs = value
 where 
 [(value, "")] = readInt 2 (`elem` "01") digitToInt xs

resolve [x] _ | x < 256 = x 
resolve xs m = m Map.! xs

inc :: Int -> [B] -> [B]
--inc 260 rs = rs ++ [Inc]
inc 511 rs = rs ++ [Inc]
inc 1023 rs = rs ++ [Inc]
inc 2047 rs = rs ++ [Inc]
inc 4095 rs = rs ++ [Inc]
inc _ rs = rs

-----------------------------
-- chunking

chunkWith :: ([a] -> ([a], [a])) -> [a] -> [[a]]
chunkWith _ [] = []
chunkWith f xs = let (h, t) = f xs
                 in h : chunkWith f t

chunksOf :: Int -> [a] -> [[a]]
chunksOf n = chunkWith (splitAt n)

----------------------------------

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