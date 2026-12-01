-- file: d2.hs (copy of d1.hs)
-- Tue Dec  1 10:46:28 CET 2026
-- intent: LZW decode algorithm (repeat) - test real data
-- usage: start [97,256,98,258,259,257,261]

--import qualified Data.Map.Strict as Map
--import Data.Map.Strict (Map)

import qualified Data.IntMap.Strict as Map
--import Data.IntMap.Strict
import Data.List (foldl')
import Data.Char (chr)

data User = User
 { output :: [[Int]],
   dictionary :: Map.IntMap [Int]
 } deriving (Show)

test (x:xs) = ab
 where
  --acu = User [[x]] Map.empty
  initial = Map.fromList [(257,[])] -- so that the next entry is 258
  acu = User [[x]] initial
  ab = foldl' func acu xs

start xs = cs
 where
  User x _ = test xs
  bs = concat x
  cs = [ chr c | c <- bs ]

extract code _ | code < 256 = Just [code]
extract 256 _ = error "256 clear-table"
extract 257 _ = error "257 end of data"
extract code dictionary = Map.lookup code dictionary

func acc code = User output' dict'
 where
  out = output acc
  dict = dictionary acc
  --ab = Map.lookup code dict -- this is more complicated
  ab = extract code dict
  current_output = case ab of
   Just word -> word
   Nothing -> previous_output ++ [pc]
  output' = out ++ [current_output]
  (c:_) = current_output
  -- insert into dict
  (max_key, _) = Map.findMax dict
  dict' = Map.insert (max_key + 1) what_to_insert dict
  previous_output = last out
  (pc:_) = previous_output
  what_to_insert = previous_output ++ [c]
  