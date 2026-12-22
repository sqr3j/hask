type Time = Int
type Behavior a = Time -> (a, Time)

lift :: (a -> b) -> Behavior a -> Behavior b
lift f h t = (f m, n)
 where (m, n) = h t

lift2 :: (a -> b -> c) -> Behavior a -> Behavior b -> Behavior c
lift2 f h1 h2 t = (f a b, t)
 where
  (a, t1) = h1 t
  (b, t2) = h2 t

alfa :: Behavior Int
alfa t = (10 + t, t + 1)

beta = lift (+3) alfa