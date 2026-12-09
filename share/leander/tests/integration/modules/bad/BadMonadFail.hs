module BadMonadFail where
-- Either has no MonadFail instance, so a do block that binds a pattern
-- that can fail is rejected in it (#180).

badFirst :: Either String [Int] -> Either String Int
badFirst e = do { (x:_) <- e; return x }
