-- Sun Dec 20 12:18:37 CET 2026
type Time = Int
type Behavior a = Time -> (a, Time)

lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = (f value, t)
 where (value, f1) = h t

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = (f value1 value2, t)
 where 
  (value1, _) = h1 t
  (value2, _) = h2 t

time :: a -> Behavior a
time a t = (a, t)

-- g . f, f runs first f t, f t should give time back
transform :: Behavior a -> Behavior b -> Behavior c
transform f g t = (a, t)
 where
  (a, _) = h2 t
  (b, _) = h1 t

data Leg = Leg String deriving Show
data LiveLeg = LiveLeg String deriving Show

leg = Leg "Boris"

makeLiveLeg :: Leg -> Behavior LiveLeg
makeLiveLeg (Leg who) = time (LiveLeg who)

-- ghci> makeLiveLeg leg 1
-- (LiveLeg "Boris",1)
-- ghci> makeLiveLeg leg 2
-- (LiveLeg "Boris",2)

-- Now the left arm
-- a problem: the arm is broken

data BrokenArm = BrokenArm String deriving Show
data LiveBrokenArm = LiveBrokenArm String deriving Show
data LiveArm = LiveArm String deriving Show
heal :: LiveBrokenArm -> LiveArm
heal (LiveBrokenArm x) = LiveArm x 

makeLiveArm :: BrokenArm -> Behavior LiveBrokenArm
makeLiveArm (BrokenArm who) = time (LiveBrokenArm who)

makeArm :: BrokenArm -> Behavior LiveArm
makeArm arm = lift heal h
 where
  h = makeLiveArm arm

arm = BrokenArm "Katrina"

-- ghci> makeArm arm 1
-- (LiveArm "Katrina",1)

-- lift f h t = f (h t)

-- The right arm
-- no whole arm available: there was a lower arm and an upper arm
data LowerArm = LowerArm String deriving Show
data UpperArm = UpperArm String deriving Show
data LiveLowerArm = LiveLowerArm String deriving Show
data LiveUpperArm = LiveUpperArm String deriving Show

data LiveRightArm = LiveRightArm {
    lower :: LiveLowerArm,
    upper :: LiveUpperArm
} deriving Show

armSurgery :: LiveLowerArm -> LiveUpperArm -> LiveRightArm
armSurgery arm1 arm2 = LiveRightArm arm1 arm2

makeRightLowerArm :: LowerArm -> Behavior LiveLowerArm
makeRightLowerArm (LowerArm who) = time (LiveLowerArm who)

makeRightUpperArm :: UpperArm -> Behavior LiveUpperArm
makeRightUpperArm (UpperArm who) = time (LiveUpperArm who)

makeRightArm :: LowerArm -> UpperArm -> Behavior LiveRightArm
makeRightArm lower upper = lift2 armSurgery h1 h2
 where
  h1 = makeRightLowerArm lower
  h2 = makeRightUpperArm upper

rightArmL = LowerArm "Alan" 
rightArmU = UpperArm "Venis"

-- ghci> makeRightArm rightArmL rightArmU 1
-- (LiveRightArm {lower = LiveLowerArm "L1", upper = LiveUpperArm "U1"},1)

data Brain = Brain String deriving Show
data Skull = Skull String deriving Show
data LiveBrain = LiveBrain String deriving Show
data LiveHead = Head {
    brain :: LiveBrain,
    skull :: Skull -- no need to be alive
} deriving Show

headSurgery :: LiveBrain -> Skull -> LiveHead
headSurgery b s = Head b s

makeBrainAlive :: Brain -> Behavior LiveBrain
makeBrainAlive (Brain who) = time (LiveBrain who)

makeHead :: Brain -> Skull -> Behavior LiveHead
makeHead b s = lift2 headSurgery h1 h2
 where
  h1 = makeBrainAlive b
  h2 = time s

brain_me = Brain "Derek"
-- skull_me = Skull "Jorik"
skull_me = Skull "Yorick"
-- makeHead brain_me skull_me 1

data Heart = Heart String deriving Show
data LiveHeart = LiveHeart String deriving Show
data BeatingHeart = BeatingHeart String deriving Show

makeHeartLive :: Heart -> Behavior LiveHeart
makeHeartLive (Heart who) = time (LiveHeart who)

makeBeatingHeart :: LiveHeart -> Behavior BeatingHeart
makeBeatingHeart (LiveHeart who) = time (BeatingHeart who)

--- that's a function composition g of f, g (f x), g . f
makeHeart :: Heart -> Behavior BeatingHeart
makeHeart heart = undefined
 where
  h1 = makeHeartLive heart