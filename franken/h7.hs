-- Sat Dec 19 12:34:00 CET 2026

data Leg = Leg deriving Show
data BrokenArm = BrokenArm deriving Show
data LiveBrokenArm = LiveBrokenArm deriving Show
data LiveArm = LiveArm deriving Show

heal :: BrokenArm -> LiveBrokenArm
heal = undefined

type Time = Float
type Behavior a = Time -> (a, Time)

-- map :: (a -> b) -> [a] -> [b]
lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = f (h t)

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = f (h1 t) (h2 t)

-- Testing
alfa :: Behavior BrokenArm
alfa t = BrokenArm

beta = lift heal alfa
