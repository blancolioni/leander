module test_74_monad_fail where

--  MonadFail, and a do block's bind of a pattern that can fail, which
--  calls fail when the value does not match (#180).

--  In a list, a value that does not match is skipped.
mfList = (do { Just x <- [Nothing, Just 3, Nothing, Just 4]; return x })
         == [3, 4]

--  In Maybe, it gives Nothing.
mfMaybe = (do { (x:_) <- Just []; return (x :: Int) }) == Nothing
          && (do { (x:_) <- Just [5]; return (x :: Int) }) == Just 5

mfFail = (fail "no" :: [Int]) == [] && (fail "no" :: Maybe Int) == Nothing

--  A literal pattern can fail too.
mfLiteral = (do { 1 <- [1, 2, 1]; return 'a' }) == "aa"

--  A pattern that cannot fail needs no MonadFail: MfCell has no instance,
--  and these binds are of a tuple, a single-constructor type, nested, and
--  an as-pattern.
data MfCell a = MfCell a

instance Functor MfCell where
    fmap f (MfCell a) = MfCell (f a)

instance Applicative MfCell where
    pure = MfCell
    MfCell f <*> MfCell a = MfCell (f a)

instance Monad MfCell where
    MfCell a >>= f = f a

mfOpen :: MfCell a -> a
mfOpen (MfCell a) = a

mfCannotFail = mfOpen (do { (a, b) <- MfCell (1, 2)
                          ; MfCell c <- MfCell (MfCell 3)
                          ; p@(d, MfCell e) <- MfCell (4, MfCell 5)
                          ; return (a + b + c + d + e + fst p) })
               == 19

--  In IO, a value that does not match is an IOError, which catch sees.
mfIO :: IO Bool
mfIO = catch (do { [x] <- return [1, 2]; return (x == 0) })
             (\e -> return True)
