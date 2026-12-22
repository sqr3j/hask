-- file: a5.hs
-- let's summarise
-- Tue Dec 22 11:32:01 CET 2026

type Time = Int
type Behavior a = Time -> (a, Time)
-- type B a = State -> (a, State)

type Behave s a = s -> (a, s) 
--type Behave state a = state -> (a, state)

-- data Either a b = Left a | Right b

time :: a -> Behavior a
time x t = (x, t)

data Leg = Leg String deriving Show
data LiveLeg = LiveLeg String deriving Show

build :: Leg -> Behavior LiveLeg
build (Leg who) = time (LiveLeg who)

data BrokenArm = BrokenArm String deriving Show
data LiveBrokenArm = LiveBrokenArm String deriving Show
data LiveArm = LiveArm String deriving Show

heal :: LiveBrokenArm -> LiveArm
heal (LiveBrokenArm who) = LiveArm who

buildArm :: BrokenArm -> Behavior LiveBrokenArm
buildArm (BrokenArm who) = time (LiveBrokenArm who)

buildArm2 :: BrokenArm -> Behavior LiveArm
buildArm2 b = lift heal (buildArm b)

-- lift :: (a1 -> a2 -> ... -> an -> b) -> Behavior a1 -> ... -> Behavior an -> Behavior b

lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = (f a, t)
 where
  (a, _) = h t

-- lift is mapM: (a -> b) -> B a -> B b

data Heart = Heart String deriving Show
data LiveHeart = LiveHeart String deriving Show
data LiveBeatingHeart = BeatingHeart String deriving Show

make :: Heart -> Behavior LiveHeart
make (Heart who) = time (LiveHeart who)

makn :: LiveHeart -> Behavior LiveBeatingHeart
makn (LiveHeart who) = time (BeatingHeart who)

-- B a -> (a -> B b) -> B b
-- bind

buildHeart :: Heart -> Behavior LiveBeatingHeart
buildHeart x = bind (make x) makn


bind :: Behavior a -> (a -> Behavior b) -> Behavior b
bind h f t = g t
 where
  (v, _) = h t
  g = f v

-- building a body (final part) introduces apply
-- apply :: B (a -> b) -> B a -> B b

data LiveBody = LiveBody {
 aLeg :: LiveLeg,
 bArm :: LiveArm,
 cHead :: LiveBeatingHeart
} deriving Show

-- what functions do we have in our disposal?
-- build :: Leg -> Behavior LiveLeg
-- buildArm2 :: BrokenArm -> Behavior LiveArm
-- buildHeart :: Heart -> Behavior LiveBeatingHeart

apply :: Behavior (a -> b) -> Behavior a -> Behavior b
apply u h t = (g v, t)
 where 
  (v, _) = h t
  (g, _) = u t

makeBody :: LiveLeg -> LiveArm -> LiveBeatingHeart -> LiveBody
makeBody leg arm heart = LiveBody leg arm heart

--recipy :: Behavior LiveLeg -> Behavior LiveArm -> Behavior LiveBeatingHeart -> Behavior LiveBody
recipy leg arm heart = d
 where
  a = time makeBody
  b = apply a (build leg)
  c = apply b (buildArm2 arm)
  d = apply c (buildHeart heart)

create = recipy (Leg "Boris") (BrokenArm "Harry") (Heart "Henry")
  
