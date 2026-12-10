-- file: g1.hs
-- Tue  8 Dec 2026 12:23:46 CET
-- intent: repeat lzw ascii85
-- usage: test "BABAABRRRA"

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.List (foldl')
import Data.Char (ord)

data A = A {
  prefix :: [Int],
  mapping :: Map [Int] Int,
  key :: Int,
  result :: [Int]
} deriving Show

xyz :: A -> Int -> A
xyz a x = mx
 where
  p = prefix a
  p' = p ++ [x]
  d = mapping a
  k = key a
  r = result a
  r' = r ++ [rp]
  -- len = length p
  -- c:_ = p
  -- rp = if len == 1 then c else d Map.! p -- resolve prefix
  rp = resolve p d
  exists = d Map.!? p'
  d' = Map.insert p' k d
  mx = case exists of
   Just _ -> A p' d k r -- exists in the dictionary
   _ -> A [x] d' (k + 1) r'

--test :: [Char] -> A
test (x:xs) = (b, r')
 where
  ys = map ord xs
  acc = A [ord x] Map.empty 256 []
  b = foldl' xyz acc ys
  p = prefix b
  d = mapping b
  r = result b
  r' = r ++ [rp]
  rp = resolve p d

resolve [x] _ | x < 256 = x 
resolve xs m = m Map.! xs