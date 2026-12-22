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