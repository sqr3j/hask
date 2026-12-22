-- file: a4 hs
-- Tue Dec 22 10:17:51 CET 2026
-- intent: haskell type classes, instance type

class Test a where
 f1 :: a -> a -> Bool
 f3 :: a -> Bool

class TestB a where
 f2 :: a -> a -> Bool

data Color = Red | Blue deriving Show

instance Test Color where
 f3 Red = True
 f3 Blue = False

 f1 Red Red = True
 f1 Blue _ = False

test1 x = c
 where
  a = f3 Red
  b = f3 Blue
  c = f1 Red Red
