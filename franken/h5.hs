data Leg = Leg deriving Show
data BrokenArm = BrokenArm deriving Show
data LiveBrokenArm = LiveBrokenArm deriving Show
data LiveArm = LiveArm deriving Show

heal :: LiveBrokenArm -> BrokenArm
heal = undefined

type Time = Float
type Behavior a = Time -> a

-- map :: (a -> b) -> [a] -> [b]
lift :: (a -> b) -> Behavior a -> Behavior b
--lift f h = \t -> 1
 --where
 

lift f h t = f (h t)

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = f (h1 t) (h2 t)

-- Testing
alfa :: Behavior Int
alfa t = 100 + (round t)

beta = lift (+1) alfa
zeta = lift (5*) beta

meta = lift2 (+) beta alfa