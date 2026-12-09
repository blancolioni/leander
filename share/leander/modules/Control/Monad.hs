module Control.Monad
  ( Functor(..), Monad(..), MonadFail(..), mapM, mapM_, sequence, sequence_, (=<<),
    when, unless, forM, forM_, foldM, foldM_, replicateM, replicateM_,
    zipWithM, zipWithM_, liftM, liftM2
  ) where

--  The monad utilities of the Haskell 2010 report, chapter 13.

when :: Monad m => Bool -> m () -> m ()
when p s = if p then s else return ()

unless :: Monad m => Bool -> m () -> m ()
unless p s = if p then return () else s

forM :: Monad m => [a] -> (a -> m b) -> m [b]
forM xs f = mapM f xs

forM_ :: Monad m => [a] -> (a -> m b) -> m ()
forM_ xs f = mapM_ f xs

foldM :: Monad m => (a -> b -> m a) -> a -> [b] -> m a
foldM f a []     = return a
foldM f a (x:xs) = f a x >>= \fax -> foldM f fax xs

foldM_ :: Monad m => (a -> b -> m a) -> a -> [b] -> m ()
foldM_ f a xs = foldM f a xs >> return ()

replicateM :: Monad m => Int -> m a -> m [a]
replicateM n x = sequence (replicate n x)

replicateM_ :: Monad m => Int -> m a -> m ()
replicateM_ n x = sequence_ (replicate n x)

zipWithM :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequence (zipWith f xs ys)

zipWithM_ :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = sequence_ (zipWith f xs ys)

liftM :: Monad m => (a1 -> r) -> m a1 -> m r
liftM f m1 = do x1 <- m1
                return (f x1)

liftM2 :: Monad m => (a1 -> a2 -> r) -> m a1 -> m a2 -> m r
liftM2 f m1 m2 = do x1 <- m1
                    x2 <- m2
                    return (f x1 x2)
