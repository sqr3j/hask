-- Mon Dec 21 10:44:04 CET 2026

type Time = Int
type Behavior a = Time -> (a, Time)

compose :: Behavior Time -> Behavior b -> Behavior b
compose f g t = (b, t)
 where
  (a, _) = f t
  (b, _) = g a

time :: a -> Behavior a
time a t = (a, t)

data Heart = Heart String deriving Show
data LiveHeart = LiveHeart String deriving Show
data BeatingHeart = BeatingHeart String deriving Show

makeHeartLive :: Heart -> Behavior LiveHeart
makeHeartLive (Heart who) = time (LiveHeart who)

makeBeating :: LiveHeart -> Behavior BeatingHeart
makeBeating (LiveHeart who) = time (BeatingHeart who) 

makeBeat :: Heart -> Behavior BeatingHeart
makeBeat heart = b
 where
  h = makeHeartLive heart
  b = bind h makeBeating 

bind :: Behavior a -> (a -> Behavior b) -> Behavior b
bind h f t = g t
 where
  (a, _) = h t
  g = f a

-- test
-- hh = Heart "Boris"
-- ghci> makeBeat hh 1
-- (BeatingHeart "Boris",1.0)

data LeftLeg = LeftLeg String deriving Show
data LiveLeg = LiveLeg String deriving Show

makeLeg :: LeftLeg -> Behavior LiveLeg
makeLeg (LeftLeg who) = time (LiveLeg who)

data LeftArm = LeftArm String deriving Show
data LiveArm = LiveArm String deriving Show

makeArm :: LeftArm -> Behavior LiveArm
makeArm (LeftArm who) = time (LiveArm who)

{-
data LiveBody = LiveBody {
  leftLeg :: LiveLeg,
  rightLeg :: LiveLeg,
  leftArm :: LiveArm,
  heart :: BeatingHeart
} deriving Show -}

data LiveBody = LiveBody {
  leftLeg :: LiveLeg,
  leftArm :: LiveArm
} deriving Show

--createBody :: LiveLeg -> LiveLeg -> LiveArm -> BeatingHeart -> LiveBody
--createBody leftLeg rightLeg leftArm heart = LiveBody leftLeg rightLeg leftArm heart

-- lift :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c

lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = (f value, t)
 where (value, f1) = h t

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = (f x1 x2, t)
 where
  (x1, _) = h1 t
  (x2, _) = h2 t

{-
I have a function createBody with 3 parameters and I can just do lift

-}

createBody :: LiveLeg -> LiveArm -> LiveBody
createBody leftLeg leftArm = LiveBody leftLeg leftArm

ab = lift createBody 
cd = lift2 createBody (makeLeg (LeftLeg "Boris"))
ef = lift2 createBody (makeLeg (LeftLeg "Boris")) (makeArm (LeftArm "Doris"))

t1 = x2
 where
  x1 leg = createBody leg
  x2 arm = x1 arm
{-
apply createBody makeLeg
createBody :: LiveLeg -> LiveArm -> LiveBody
makeLeg :: LeftLeg -> Behavior LiveLeg
lift :: (a -> b) -> Behavior a -> Behavior b
lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c

createBody :: LiveLeg -> LiveArm -> LiveBody
ab = lift createBody 
ab :: Behavior LiveLeg -> Behavior (LiveArm -> LiveBody)
bind :: Behavior a -> (a -> Behavior b) -> Behavior b
Behavior LiveLeg -> (LiveLeg -> ...) -> Behavior b

apply :: Behavior (a -> b) -> Behavior a -> Behavior b

cd :: Behavior (LiveArm -> LiveBody)
-}

--apply :: (a -> b) -> Behavior a -> 
--apply f h 

apply :: Behavior (a -> b) -> Behavior a -> Behavior b
apply fh h t = (f v, t)
 where
  (v, _) = h t
  (f, _) = fh t
  
--create ::
create = apply (time createBody) (makeLeg (LeftLeg "Boris"))
cr2 = apply create (makeArm (LeftArm "Doris"))

{-
lift :: (a -> b) -> Behavior a -> Behavior b
what if I change places
slsl :: Behavior a -> Behavior b -> (a -> b)

lift h g = undefined
 where 

lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = (f value, t)
 where (value, f1) = h t
-}