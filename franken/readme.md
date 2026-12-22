Tue Dec 22 10:17:51 CET 2026

ghci> :i Functor
type Functor :: (* -> *) -> Constraint
class Functor f where
  fmap :: (a -> b) -> f a -> f b
  (<$) :: a -> f b -> f a
  {-# MINIMAL fmap #-}
  	-- Defined in ‘GHC.Internal.Base’
instance Functor ((->) r) -- Defined in ‘GHC.Internal.Base’
instance Functor IO -- Defined in ‘GHC.Internal.Base’
instance Functor [] -- Defined in ‘GHC.Internal.Base’
instance Functor Maybe -- Defined in ‘GHC.Internal.Base’

lift :: (a -> b) -> Behavior a -> Behavior b

type Time = Float
type Behavior a = Time -> a

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = f (h1 t) (h2 t)

:i Applicative
type Applicative :: (* -> *) -> Constraint
class Functor f => Applicative f where
  pure :: a -> f a
  (<*>) :: f (a -> b) -> f a -> f b
  liftA2 :: (a -> b -> c) -> f a -> f b -> f c
  (*>) :: f a -> f b -> f b
  (<*) :: f a -> f b -> f a
  {-# MINIMAL pure, ((<*>) | liftA2) #-}
  	-- Defined in ‘GHC.Internal.Base’

:i Monad
type Monad :: (* -> *) -> Constraint
class Applicative m => Monad m where
  (>>=) :: m a -> (a -> m b) -> m b
  (>>) :: m a -> m b -> m b
  return :: a -> m a
  {-# MINIMAL (>>=) #-}

Dr FrankenFunctor and the Monadster

from f#
type S<'State, 'Value> = S of ('State -> 'Value * 'State)

in haskell that would be
data Behave s a = s -> (a, s) 

lift -> map
lift2 -> map2M : (a -> b -> c) -> B a -> B b -> B c
lift3 -> map3M 