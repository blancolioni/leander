module Prelude
  ( Bool(..), Either(..), IO(..), IOError, Maybe(..), Ordering(..),
    String, ShowS, ReadS, FilePath,
    Applicative(..), Bounded(..), Enum(..), Eq(..), Functor(..),
    Monad(..), MonadFail(..), Num(..), Ord(..), Read(..), Show(..),
    Real(..), Integral(..), Fractional(..), RealFrac(..),
    Floating(..), RealFloat(..),
    Ratio(..), Rational, all, and, any,
    appendFile, asTypeOf, break, catch, concat, concatMap, const, curry,
    cycle, drop, dropWhile, either, elem, error, even,
    filter, flip, foldl, foldl', foldl1, foldr, foldr1, fromIntegral,
    fst, gcd, getChar, getContents, getLine, head, id, init, interact,
    ioError, iterate, last, lcm, length, lex, lines, lookup, map, mapM,
    mapM_, maximum, maybe, minimum, not, notElem, null, odd, or,
    otherwise, print, product, putChar, putStr, putStrLn,
    read, readFile, readIO, readLn, readParen, reads, realToFrac,
    repeat,
    replicate, reverse, scanl, scanl1, scanr, scanr1, seq,
    sequence, sequence_, showChar, showParen, showString, shows, snd,
    span, splitAt, subtract, sum, tail, take, takeWhile, uncurry,
    undefined, unlines, until, unwords, unzip, unzip3, userError, words, writeFile,
    zip, zip3, zipWith, zipWith3, (!!), ($), ($!), (&&), (++), (.),
    (||), (^), (^^), (=<<), (<$>), (<$), (*>), (<*)
  ) where

type String = [Char]

foreign import skit "#eq" #primIntEq :: Int -> Int -> Bool
foreign import skit "#eq" #primCharEq :: Char -> Char -> Bool

foreign import skit "#id" #primIntToChar :: Int -> Char
-- Until Integer is arbitrary precision (#86), an Integer is an Int.
foreign import skit "#id" #primIntegerToInt :: Integer -> Int
foreign import skit "#id" #primIntToInteger :: Int -> Integer
foreign import skit "#id" #primCharToInt :: Char -> Int

foreign import skit "#le" #primIntLeq :: Int -> Int -> Bool

foreign import skit "#add" #primIntAdd :: Int -> Int -> Int
foreign import skit "#mul" #primIntMul :: Int -> Int -> Int
foreign import skit "#sub" #primIntSub :: Int -> Int -> Int
foreign import skit "#div" #primIntDiv :: Int -> Int -> Int
foreign import skit "#mod" #primIntMod :: Int -> Int -> Int

foreign import skit "#doubleEq" #primDoubleEq :: Double -> Double -> Bool
foreign import skit "#doubleLe" #primDoubleLeq :: Double -> Double -> Bool
foreign import skit "#doubleAdd" #primDoubleAdd :: Double -> Double -> Double
foreign import skit "#doubleSub" #primDoubleSub :: Double -> Double -> Double
foreign import skit "#doubleMul" #primDoubleMul :: Double -> Double -> Double
foreign import skit "#doubleDiv" #primDoubleDiv :: Double -> Double -> Double
foreign import skit "#doubleNegate" #primDoubleNegate :: Double -> Double
foreign import skit "#doubleToInt" #primDoubleToInt :: Double -> Int
foreign import skit "#doubleWhole" #primDoubleWhole :: Double -> Double
foreign import skit "#doubleExp" #primDoubleExp :: Double -> Double
foreign import skit "#doubleLog" #primDoubleLog :: Double -> Double
foreign import skit "#doubleSqrt" #primDoubleSqrt :: Double -> Double
foreign import skit "#doubleSin" #primDoubleSin :: Double -> Double
foreign import skit "#doubleCos" #primDoubleCos :: Double -> Double
foreign import skit "#doubleTan" #primDoubleTan :: Double -> Double
foreign import skit "#doubleAsin" #primDoubleAsin :: Double -> Double
foreign import skit "#doubleAcos" #primDoubleAcos :: Double -> Double
foreign import skit "#doubleAtan" #primDoubleAtan :: Double -> Double
foreign import skit "#doubleSinh" #primDoubleSinh :: Double -> Double
foreign import skit "#doubleCosh" #primDoubleCosh :: Double -> Double
foreign import skit "#doubleTanh" #primDoubleTanh :: Double -> Double
foreign import skit "#doubleAsinh" #primDoubleAsinh :: Double -> Double
foreign import skit "#doubleAcosh" #primDoubleAcosh :: Double -> Double
foreign import skit "#doubleAtanh" #primDoubleAtanh :: Double -> Double
foreign import skit "#doublePower" #primDoublePower :: Double -> Double -> Double
foreign import skit "#doubleAtan2" #primDoubleAtan2 :: Double -> Double -> Double
foreign import skit "#doubleScale" #primDoubleScale :: Double -> Int -> Double
foreign import skit "#doubleExponent" #primDoubleExponent :: Double -> Int
foreign import skit "#doubleDigits" #doubleDigits :: Int
foreign import skit "#doubleMinExponent" #doubleMinExponent :: Int
foreign import skit "#doubleMaxExponent" #doubleMaxExponent :: Int
foreign import skit "#doubleChar" #primDoubleChar :: Char -> Int -> Int
foreign import skit "#doubleRead" #primDoubleRead :: Int -> Double
foreign import skit "#doubleShow" #primDoubleShow :: Double -> String
foreign import skit "#intToDouble" #primIntToDouble :: Int -> Double

foreign import skit "#seq" #primSeq :: a -> b -> b
foreign import skit "#trace" #trace :: a -> a
foreign import skit "#errorChar" #errorChar :: Char -> Int -> Int
foreign import skit "#errorRaise" #errorRaise :: Int -> a

foreign import skit "#putChar" #primPutChar :: Int -> Int -> Char -> Int
foreign import skit "#getChar" #primGetChar :: Int -> Int -> Int
foreign import skit "#pathChar" #primPathChar :: Char -> Int -> Int
foreign import skit "#openFile" #primOpenFile :: Int -> Int -> Int
foreign import skit "#closeFile" #primCloseFile :: Int -> Int -> Int

foreign import skit "#minInt" #minInt :: Int
foreign import skit "#maxInt" #maxInt :: Int

infixr 9  .
infixr 8  ^, ^^, **
infixl 9  !!
infixl 7  *, /, `quot`, `rem`, `div`, `mod`
infixl 6  +, -

-- The (:) operator is built-in syntax, and cannot legally be given
-- a fixity declaration; but its fixity is given by:
--   infixr 5  :
-- and the parser applies it.
infixr 5  ++
infix  4  ==, /=, <, <=, >=, >, `elem`, `notElem`
-- Not a Haskell 2010 Prelude class, but base gives (<*>) this fixity.
infixl 4  <*>, <$>, <$, *>, <*
infixr 3  &&
infixr 2  ||
infixl 1  >>, >>=
infixr 1  =<<
infixr 0  $, $!, `seq`

class Eq a where
    (==), (/=) :: a -> a -> Bool
    x /= y = not (x == y)
    x == y = not (x /= y)

class Eq a => Ord a where
    (<), (<=), (>=), (>) :: a -> a -> Bool
    compare :: a -> a -> Ordering
    max, min :: a -> a -> a
         
    x <= y           =  compare x y /= GT  
    x <  y           =  compare x y == LT  
    x >= y           =  compare x y /= LT  
    x >  y           =  compare x y == GT

    compare x y       =  if x == y then EQ
                         else if x <= y then LT
                         else GT
    max x y           =  if x <= y then y else x
    min x y           =  if x <= y then x else y
    
-- Show, as in the Haskell 2010 Report (section 6.3.3 and the
-- PreludeText module of chapter 9).  An instance defines show or
-- showsPrec; showList is what lets a list of Char show as a string.

type ShowS = String -> String

class Show a where
    showsPrec :: Int -> a -> ShowS
    show      :: a -> String
    showList  :: [a] -> ShowS

        -- Minimal complete definition: show or showsPrec
    showsPrec _ x s = show x ++ s
    show x          = showsPrec 0 x ""

    -- Only class methods and exported names here: a module that imports
    -- the Prelude compiles these defaults again, and sees only what the
    -- Prelude exports.
    showList []     = showString "[]"
    showList (x:xs) = showChar '[' . shows x . showl xs
        where showl []     = showChar ']'
              showl (y:ys) = showChar ',' . shows y . showl ys

shows :: Show a => a -> ShowS
shows = showsPrec 0

showChar :: Char -> ShowS
showChar = (:)

showString :: String -> ShowS
showString = (++)

showParen :: Bool -> ShowS -> ShowS
showParen b p = if b then showChar '(' . p . showChar ')' else p

class  Enum a  where  
    succ, pred       :: a -> a  
    toEnum           :: Int -> a  
    fromEnum         :: a -> Int  
    enumFrom         :: a -> [a]             -- [n..]  
    enumFromThen     :: a -> a -> [a]        -- [n,n'..]  
    enumFromTo       :: a -> a -> [a]        -- [n..m]  
    enumFromThenTo   :: a -> a -> a -> [a]   -- [n,n'..m]  
 
        -- Minimal complete definition:  
        --      toEnum, fromEnum  
        --  
        -- NOTE: these default methods only make sense for types  
        --       that map injectively into Int using fromEnum  
        --       and toEnum.  
    succ             =  toEnum . (+1) . fromEnum  
    pred             =  toEnum . (subtract 1) . fromEnum  
    enumFrom x       =  map toEnum [fromEnum x ..]  
    enumFromTo x y   =  map toEnum [fromEnum x .. fromEnum y]  
    enumFromThen x y =  map toEnum [fromEnum x, fromEnum y ..]  
    enumFromThenTo x y z =  
                        map toEnum [fromEnum x, fromEnum y .. fromEnum z]
                        
class Bounded a where
    minBound :: a
    maxBound :: a

-- Numeric classes  
 
class  (Eq a, Show a) => Num a  where  
    (+), (-), (*)    :: a -> a -> a  
    negate           :: a -> a  
    abs, signum      :: a -> a  
    fromInteger      :: Integer -> a  
 
        -- Minimal complete definition:  
        --      All, except negate or (-)  
    x - y            =  x + negate y  
    negate x         =  0 - x 
    
class Functor f where
    fmap :: (a -> b) -> f a -> f b

class (Functor f) => Applicative f where
    pure :: a -> f a
    (<*>) :: f (a -> b) -> f a -> f b

-- Applicative is Monad's superclass, as in base (the Applicative-Monad
-- Proposal) rather than the Haskell 2010 Report, which has no
-- Applicative.  So a monad's return is its pure unless it says otherwise.
class Applicative m => Monad m where
    return :: a -> m a
    (>>=) :: m a -> (a -> m b) -> m b
    (>>) :: m a -> m b -> m b
    return = pure
    m >> k = m >>= \_ -> k

-- MonadFail, as in base rather than the Haskell 2010 Report, whose Monad
-- has fail itself.  A do block's bind of a pattern that can fail calls
-- fail when the value does not match, so it needs an instance; a bind of
-- a pattern that cannot fail, such as a tuple, does not (#180).
class Monad m => MonadFail m where
    fail :: String -> m a

instance MonadFail [] where
    fail _ = []

instance MonadFail Maybe where
    fail _ = Nothing

instance MonadFail IO where
    fail s = ioError (userError s)

instance Eq Bool where
    True == b = b
    False == b = not b

instance Show Bool where
    show True  = "True"
    show False = "False"

-- Bool is built in rather than declared here, so it cannot derive these.
instance Ord Bool where
    False <= _ = True
    True  <= b = b

instance Enum Bool where
    fromEnum False = 0
    fromEnum True  = 1
    toEnum 0 = False
    toEnum 1 = True
    toEnum _ = error "Prelude.Enum.Bool.toEnum: bad argument"
    enumFrom x = enumFromTo x True
    enumFromThen x y = enumFromThenTo x y (fromEnum y >= fromEnum x)

instance Bounded Bool where
    minBound = False
    maxBound = True

instance Bounded Int where
  minBound = #minInt
  maxBound = #maxInt

instance Bounded Char where
  minBound = toEnum 0
  maxBound = toEnum 1114111

instance Enum Int where
  succ = (+1)
  pred = \x -> x - 1
  toEnum = id
  fromEnum = id
  enumFrom x = x : enumFrom (x + 1)
  -- Each step is the gap between the first two, which may be downwards.
  enumFromThen n n' = n : enumFromThen n' (n' + n' - n)
  enumFromTo lo hi = if lo > hi
                     then []
                     else lo : enumFromTo (lo + 1) hi
  enumFromThenTo n n' m = if (if n' >= n then n > m else n < m)
                          then []
                          else n : enumFromThenTo n' (n' + n' - n) m

instance Show Int where
  showsPrec d x = showParen (x < 0 && d > 6) (showString (showSignedInt x))

showSignedInt :: Int -> String
showSignedInt x = if x == 0
                  then "0"
                  else if x < 0
                  then '-' : reverse (showUnsignedInt (0 - x))
                  else reverse (showUnsignedInt x)
                
showUnsignedInt :: Int -> [Char]
showUnsignedInt 0 = ""
showUnsignedInt n = toEnum (units + 48) : showUnsignedInt rest
    where units = mod n 10
          rest  = div n 10
                       
instance Eq Char where
  (==) = #primCharEq

instance Ord Char where
  (<=) c c' = fromEnum c <= fromEnum c'

instance Enum Char where
  toEnum = #primIntToChar
  fromEnum = #primCharToInt

instance Show Char where
  showsPrec _ c = if c == '\''
                  then showString "'\\''"
                  else showChar '\'' . showLitChar c . showChar '\''

  showList cs = showChar '"' . showLitString cs . showChar '"'

-- How a character is written inside a literal (Haskell 2010, section
-- 2.6).  Written with guards rather than character patterns, which the
-- compiler does not take yet.

showLitChar :: Char -> ShowS
showLitChar c
  | c > '\DEL'  = showChar '\\' . protectEsc isDecDigit (shows (fromEnum c))
  | c == '\DEL' = showString "\\DEL"
  | c == '\\'   = showString "\\\\"
  | c >= ' '    = showChar c
  | c == '\a'   = showString "\\a"
  | c == '\b'   = showString "\\b"
  | c == '\f'   = showString "\\f"
  | c == '\n'   = showString "\\n"
  | c == '\r'   = showString "\\r"
  | c == '\t'   = showString "\\t"
  | c == '\v'   = showString "\\v"
  | c == '\SO'  = protectEsc (\h -> h == 'H') (showString "\\SO")
  | otherwise   = showString ('\\' : asciiTab !! fromEnum c)

-- Inside a string, a double quote is escaped too.
showLitString :: String -> ShowS
showLitString []     = id
showLitString (c:cs) = if c == '"'
                       then showString "\\\"" . showLitString cs
                       else showLitChar c . showLitString cs

-- A numeric escape followed by a digit, or \SO followed by H, needs \&
-- between them so that it reads back the same.
protectEsc :: (Char -> Bool) -> ShowS -> ShowS
protectEsc p f = f . cont
    where cont s = case s of
                     []    -> s
                     (c:_) -> if p c then "\\&" ++ s else s

isDecDigit :: Char -> Bool
isDecDigit c = c >= '0' && c <= '9'

asciiTab :: [String]
asciiTab = ["NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL",
            "BS",  "HT",  "LF",  "VT",  "FF",  "CR",  "SO",  "SI",
            "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB",
            "CAN", "EM",  "SUB", "ESC", "FS",  "GS",  "RS",  "US",
            "SP"]
  
instance Functor [] where
    fmap f [] = []
    fmap f (x:xs) = f x : fmap f xs

instance Applicative [] where
    pure x = [x]
    fs <*> xs = concat (map (\f -> map f xs) fs)

instance Monad [] where
    xs >>= f = concat (map f xs)

-- A function from r is a functor, and the reader monad: each step is
-- given the same r.  Not in the Haskell 2010 Prelude, but in base's, as
-- are the instances for Either e and ((,) a) (#84).
instance Functor ((->) r) where
    fmap f g = \x -> f (g x)

instance Applicative ((->) r) where
    pure x  = \_ -> x
    f <*> g = \x -> f x (g x)

instance Monad ((->) r) where
    m >>= k = \x -> k (m x) x

instance Functor ((,) a) where
    fmap f (a, x) = (a, f x)

instance (Show a) => Show [a] where
    showsPrec _ = showList

-- Lists compare element by element, and a prefix comes first.
instance (Ord a) => Ord [a] where
    compare [] []         = EQ
    compare [] (_:_)      = LT
    compare (_:_) []      = GT
    compare (x:xs) (y:ys) = case compare x y of
                              EQ -> compare xs ys
                              o  -> o

instance (Eq a) => Eq [a] where
    (==) [] = \ys -> case ys of
                    [] -> True
                    _  -> False
    (==) (x:xs) = \ys -> case ys of
                    [] -> False
                    (y:ys') -> x == y && xs == ys'

data Ordering = LT | EQ | GT deriving (Eq, Ord, Enum, Bounded)

instance Show Ordering where
    show LT = "LT"
    show EQ = "EQ"
    show GT = "GT"

instance Show () where
    show _ = "()"

instance Eq () where
    _ == _ = True

instance Ord () where
    _ <= _ = True

instance Enum () where
    fromEnum _ = 0
    toEnum 0 = ()
    toEnum _ = error "Prelude.Enum.().toEnum: bad argument"
    enumFrom _ = [()]
    enumFromThen _ _ = repeat ()

instance Bounded () where
    minBound = ()
    maxBound = ()

otherwise :: Bool
otherwise = True

id :: a -> a
id x = x

const :: a -> b -> a
const x y = x

(.) :: (b -> c) -> (a -> b) -> (a -> c)
f . g = \x -> f (g x)

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

seq :: a -> b -> b
seq = #primSeq

($) :: (a -> b) -> a -> b
f $ x = f x

($!) :: (a -> b) -> a -> b
f $! x = seq x (f x)

not :: Bool -> Bool
not True = False
not False = True

(&&), (||) :: Bool -> Bool -> Bool
True && b = b
False && _ = False

True || _ = True
False || b = b

null :: [a] -> Bool
null [] = True
null (x:xs) = False

length :: [a] -> Int
length [] = 0
length (x:xs) = 1 + length xs

 -- List index (subscript) operator, 0-origin  
(!!)                :: [a] -> Int -> a  
[]     !! _         =  error "Prelude.!!: index too large"  
(x:_)  !! 0         =  x  
(_:xs) !! n         =  xs !! (n-1)

map :: (a -> b) -> [a] -> [b]
map f [] = []
map f (x:xs) = f x : map f xs

 -- iterate f x returns an infinite list of repeated applications of f to x:  
-- iterate f x == [x, f x, f (f x), ...]  
iterate          :: (a -> a) -> a -> [a]  
iterate f x      =  x : iterate f (f x)

-- repeat x is an infinite list, with x the value of every element.  
repeat           :: a -> [a]  
repeat x         =  xs where xs = x:xs

-- replicate n x is a list of length n with x the value of every element  
replicate        :: Int -> a -> [a]  
replicate n x    =  take n (repeat x)

-- cycle ties a finite list into a circular one, or equivalently,  
-- the infinite repetition of the original list.  It is the identity  
-- on infinite lists.  
 
cycle            :: [a] -> [a]  
cycle []         =  error "Prelude.cycle: empty list"  
cycle xs         =  xs' where xs' = xs ++ xs'

take :: Int -> [a] -> [a]
take 0 _ = []
take _ [] = []
take n (x:xs) = x : take (n - 1) xs

drop                   :: Int -> [a] -> [a]  
drop 0 xs              =  xs
drop _ []              =  []  
drop n (x:xs)          =  drop (n - 1) xs 

-- takeWhile, applied to a predicate p and a list xs, returns the longest  
-- prefix (possibly empty) of xs of elements that satisfy p.  dropWhile p xs  
-- returns the remaining suffix.  span p xs is equivalent to  
-- (takeWhile p xs, dropWhile p xs), while break p uses the negation of p.  
 
takeWhile               :: (a -> Bool) -> [a] -> [a]  
takeWhile p []          =  []  
takeWhile p (x:xs)      = if p x then x : takeWhile p xs else []  

dropWhile               :: (a -> Bool) -> [a] -> [a]  
dropWhile p []          =  []  
dropWhile p (x:xs)      = if p x then dropWhile p xs else (x:xs)

span, break             :: (a -> Bool) -> [a] -> ([a],[a])  
span p []            = ([],[])  
span p (x:xs) = if p x
                then let ys = span p xs
                     in (x:fst ys,snd ys)
                else ([],x:xs)

break p                 =  span (not . p)

 -- maximum and minimum return the maximum or minimum value from a list,  
-- which must be non-empty, finite, and of an ordered type.  
maximum, minimum :: (Ord a) => [a] -> a  
maximum []       =  error "Prelude.maximum: empty list"  
maximum xs       =  foldl1 max xs

minimum []       =  error "Prelude.minimum: empty list"  
minimum xs       =  foldl1 min xs 
-- zip takes two lists and returns a list of corresponding pairs.  If one  
-- input list is short, excess elements of the longer list are discarded.  
-- zip3 takes three lists and returns a list of triples.  Zips for larger  
-- tuples are in the List library  
 
zip              :: [a] -> [b] -> [(a,b)]  
zip x y = case x of
            []     -> []
            (x:xs) -> case y of
                        []     -> []
                        (y:ys) -> (x,y) : zip xs ys

zipWith              :: (a->b->c) -> [a]->[b]->[c]  
zipWith z as bs = case as of
            []     -> []
            (a:as) -> case bs of
                        []     -> []
                        (b:bs) -> z a b : zipWith z as bs


zip3             :: [a] -> [b] -> [c] -> [(a,b,c)]
zip3             =  zipWith3 (,,)

zipWith3         :: (a->b->c->d) -> [a]->[b]->[c]->[d]
zipWith3 z as bs cs = case as of
            []     -> []
            (a:as) -> case bs of
                        []     -> []
                        (b:bs) -> case cs of
                                    []     -> []
                                    (c:cs) -> z a b c : zipWith3 z as bs cs

-- unzip transforms a list of pairs into a pair of lists, and unzip3 a
-- list of triples into a triple of lists.  Each list is built lazily: the
-- pattern binding in the where clause matches only when a list is used.

unzip                :: [(a,b)] -> ([a],[b])
unzip []             =  ([], [])
unzip ((a,b):ps)     =  (a:as, b:bs)
                        where (as, bs) = unzip ps

unzip3               :: [(a,b,c)] -> ([a],[b],[c])
unzip3 []            =  ([], [], [])
unzip3 ((a,b,c):ts)  =  (a:as, b:bs, c:cs)
                        where (as, bs, cs) = unzip3 ts

concatMap :: (a -> [b]) -> [a] -> [b]
concatMap f = concat . map f

-- scanl is foldl keeping every intermediate value, scanr foldr's.
scanl :: (a -> b -> a) -> a -> [b] -> [a]
scanl f q ls = q : (case ls of
                      []   -> []
                      x:xs -> scanl f (f q x) xs)

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 f (x:xs) = scanl f x xs
scanl1 _ []     = []

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr _ q0 []     = [q0]
scanr f q0 (x:xs) = f x (head qs) : qs
    where qs = scanr f q0 xs

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ []     = []
scanr1 _ [x]    = [x]
scanr1 f (x:xs) = f x (head qs) : qs
    where qs = scanr1 f xs

foldr1 :: (a -> a -> a) -> [a] -> a
foldr1 _ [x]    = x
foldr1 f (x:xs) = f x (foldr1 f xs)
foldr1 _ []     = error "Prelude.foldr1: empty list"

splitAt :: Int -> [a] -> ([a], [a])
splitAt n xs = (take n xs, drop n xs)

-- lines and words break a string at newlines and at white space;
-- unlines and unwords put them back.
lines :: String -> [String]
lines [] = []
lines s  = let (l, rest) = break (== '\n') s
           in l : (case rest of
                     []    -> []
                     _:s'' -> lines s'')

words :: String -> [String]
words s = case dropWhile isSpace s of
            []  -> []
            s'  -> let (w, s'') = break isSpace s'
                   in w : words s''

unlines :: [String] -> String
unlines = concatMap (++ "\n")

unwords :: [String] -> String
unwords [] = []
unwords ws = foldr1 (\w s -> w ++ ' ' : s) ws

filter :: (a -> Bool) -> [a] -> [a]
filter p [] = []
filter p (x:xs) = if p x then x : filter p xs else filter p xs

sum, product :: Num a => [a] -> a
sum = foldl' (+) 0
product = foldl' (*) 1

concat :: [[a]] -> [a]
concat [] = []
concat (xs:xss) = xs ++ concat xss

reverse :: [a] -> [a]
reverse xs = let rev []     acc = acc
                 rev (x:xs) acc = rev xs (x:acc)
             in rev xs []
                
 -- and returns the conjunction of a Boolean list.  For the result to be  
-- True, the list must be finite; False, however, results from a False  
-- value at a finite index of a finite or infinite list.  or is the  
-- disjunctive dual of and.  
and, or          :: [Bool] -> Bool  
and              =  foldr (&&) True  
or               =  foldr (||) False

-- Applied to a predicate and a list, any determines if any element  
-- of the list satisfies the predicate.  Similarly, for all.  
any, all         :: (a -> Bool) -> [a] -> Bool  
any p            =  or . map p  
all p            =  and . map p

-- elem is the list membership predicate, usually written in infix form,  
-- e.g., x ‘elem‘ xs.  notElem is the negation.  
elem, notElem    :: (Eq a) => a -> [a] -> Bool  
elem x           =  any (== x)  
notElem x        =  all (/= x) 

-- lookup key assocs looks up a key in an association list.  
lookup           :: (Eq a) => a -> [(a,b)] -> Maybe b  
lookup key []    =  Nothing  
lookup key (xy:xys) = if fst xy == key then Just (snd xy) else lookup key xys
    
(++) :: [a] -> [a] -> [a]
(++) [] ys = ys
(++) (x:xs) ys = x : (xs ++ ys)

zero :: Int -> Bool
zero 0 = True
zero _ = False

small :: Int -> Bool
small 0 = True
small 1 = True
small 2 = True
small 3 = True
small x = False

subtract :: Num a => a -> a -> a
subtract x y = y - x

-- component projections for pairs:
-- (NB: not provided for triples, quadruples, etc.)

fst              :: (a,b) -> a
fst (x,y)        =  x


snd              :: (a,b) -> b
snd (x,y)        =  y

-- curry converts an uncurried function to a curried function;
-- uncurry converts a curried function to a function on pairs.

curry            :: ((a, b) -> c) -> a -> b -> c
curry f x y      =  f (x, y)


uncurry          :: (a -> b -> c) -> ((a, b) -> c)
uncurry f p      =  f (fst p) (snd p)

--  The message goes to the machine a character at a time: foldl' forces
--  each #errorChar call before the next, so they run in order, and only
--  then does #errorRaise raise what they built.
error :: [Char] -> a
error s = #errorRaise (foldl' (\count c -> #errorChar c count) 0 s)

undefined :: a
undefined = error "Prelude.undefined"

head :: [a] -> a
head (x:_) = x
head [] = error "Prelude.head: empty list"

tail :: [a] -> [a]
tail (_:xs) = xs
tail [] = error "Prelude.tail: empty list"

last             :: [a] -> a  
last (x:xs)      =  if null xs then x else last xs 
last []          =  error "Prelude.last: empty list"

init             :: [a] -> [a]  
init (x:xs)      =  if null xs then [] else x : init xs  
init []          =  error "Prelude.init: empty list"


foldr            :: (a -> b -> b) -> b -> [a] -> b
foldr f z []     =  z
foldr f z (x:xs) =  f x (foldr f z xs)

-- foldl, applied to a binary operator, a starting value (typically the  
-- left-identity of the operator), and a list, reduces the list using  
-- the binary operator, from left to right:  
--  foldl f z [x1, x2, ..., xn] == (...((z ‘f‘ x1) ‘f‘ x2) ‘f‘...) ‘f‘ xn  
-- foldl1 is a variant that has no starting value argument, and  thus must  
-- be applied to non-empty lists.  scanl is similar to foldl, but returns  
-- a list of successive reduced values from the left:  
--      scanl f z [x1, x2, ...] == [z, z ‘f‘ x1, (z ‘f‘ x1) ‘f‘ x2, ...]  
-- Note that  last (scanl f z xs) == foldl f z xs.  
-- scanl1 is similar, again without the starting element:  
--      scanl1 f [x1, x2, ...] == [x1, x1 ‘f‘ x2, ...]  
 
foldl            :: (a -> b -> a) -> a -> [b] -> a  
foldl f z []     =  z  
foldl f z (x:xs) =  foldl f (f z x) xs

foldl1           :: (a -> a -> a) -> [a] -> a  
foldl1 f (x:xs)  =  foldl f x xs  
foldl1 _ []      =  error "Prelude.foldl1: empty list"

foldl' f z [] = z
foldl' f z (x:xs) = let z' = f z x
                    in seq z' $ foldl' f z' xs
                       
-- Maybe type

data  Maybe a  =  Nothing | Just a deriving (Eq, Ord)

maybe :: b -> (a -> b) -> Maybe a -> b
maybe n f Nothing  =  n
maybe n f (Just x) =  f x

instance (Show a) => Show (Maybe a) where
    showsPrec _ Nothing  = showString "Nothing"
    showsPrec d (Just x) = showParen (d > 10) (showString "Just " . showsPrec 11 x)

instance Functor Maybe where
    fmap f Nothing = Nothing
    fmap f (Just x) = Just (f x)

instance Applicative Maybe where
    pure = Just
    Nothing <*> _ = Nothing
    (Just f) <*> mx = fmap f mx

instance Monad Maybe where
    Nothing >>= _ = Nothing
    (Just x) >>= f = f x

 -- Either type  
 
data  Either a b  =  Left a | Right b   deriving (Eq, Ord)

instance (Show a, Show b) => Show (Either a b) where
    showsPrec d (Left x)  = showParen (d > 10) (showString "Left " . showsPrec 11 x)
    showsPrec d (Right y) = showParen (d > 10) (showString "Right " . showsPrec 11 y)

-- Left stops a computation, carrying its value through untouched.
instance Functor (Either e) where
    fmap _ (Left e)  = Left e
    fmap f (Right x) = Right (f x)

instance Applicative (Either e) where
    pure = Right
    Left e  <*> _ = Left e
    Right f <*> r = fmap f r

instance Monad (Either e) where
    Left e  >>= _ = Left e
    Right x >>= k = k x

either               :: (a -> c) -> (b -> c) -> Either a b -> c  
either f g (Left x)  =  f x  
either f g (Right y) =  g y

-- The rest of the numeric classes of the Report (section 6.4).  Integer
-- is an Int until #86, and Rational is a Ratio Int.

infixl 7 :%

-- A ratio in lowest terms, with a positive denominator.  Data.Ratio
-- makes one with (%), and takes it apart with numerator and denominator.
data Ratio a = a :% a

type Rational = Ratio Int

class (Num a, Ord a) => Real a where
    toRational :: a -> Rational

class (Real a, Enum a) => Integral a where
    quot, rem, div, mod :: a -> a -> a
    quotRem, divMod     :: a -> a -> (a, a)
    toInteger           :: a -> Integer

        -- Minimal complete definition: quotRem, toInteger
    quot n d    = fst (quotRem n d)
    rem n d     = snd (quotRem n d)
    div n d     = fst (divMod n d)
    mod n d     = snd (divMod n d)
    divMod n d  = let qr = quotRem n d
                      q  = fst qr
                      r  = snd qr
                  in if signum r == negate (signum d) then (q - 1, r + d)
                     else qr

class Num a => Fractional a where
    (/)          :: a -> a -> a
    recip        :: a -> a
    fromRational :: Rational -> a

        -- Minimal complete definition: fromRational and (recip or (/))
    recip x = 1 / x
    x / y   = x * recip y

class (Real a, Fractional a) => RealFrac a where
    properFraction                :: Integral b => a -> (b, a)
    truncate, round               :: Integral b => a -> b
    ceiling, floor                :: Integral b => a -> b

        -- Minimal complete definition: properFraction
    truncate x = fst (properFraction x)
    round x    = let nr = properFraction x
                     n  = fst nr
                     r  = snd nr
                     m  = if r < 0 then n - 1 else n + 1
                     s  = signum (abs r - 1 / 2)
                 in if s < 0 then n
                    else if s == 0 then (if even n then n else m)
                    else m
    ceiling x  = let nr = properFraction x
                 in if snd nr > 0 then fst nr + 1 else fst nr
    floor x    = let nr = properFraction x
                 in if snd nr < 0 then fst nr - 1 else fst nr

class Fractional a => Floating a where
    pi                  :: a
    exp, log, sqrt      :: a -> a
    (**), logBase       :: a -> a -> a
    sin, cos, tan       :: a -> a
    asin, acos, atan    :: a -> a
    sinh, cosh, tanh    :: a -> a
    asinh, acosh, atanh :: a -> a

        -- Minimal complete definition: pi, exp, log, sin, cos, sinh, cosh,
        -- asin, acos, atan, asinh, acosh, atanh
    x ** y      = exp (log x * y)
    logBase x y = log y / log x
    sqrt x      = x ** (1 / 2)
    tan x       = sin x / cos x
    tanh x      = sinh x / cosh x

-- Without decodeFloat until #86: a Double's 53-bit mantissa does not fit
-- an Int.  So exponent, significand and scaleFloat, which the Report
-- defines by it, are left to the instance.
class (RealFrac a, Floating a) => RealFloat a where
    floatRadix                     :: a -> Integer
    floatDigits                    :: a -> Int
    floatRange                     :: a -> (Int, Int)
    encodeFloat                    :: Integer -> Int -> a
    exponent                       :: a -> Int
    significand                    :: a -> a
    scaleFloat                     :: Int -> a -> a
    isNaN, isInfinite              :: a -> Bool
    isDenormalized, isNegativeZero :: a -> Bool
    isIEEE                         :: a -> Bool
    atan2                          :: a -> a -> a

        -- Minimal complete definition: all but encodeFloat, significand
        -- and atan2
    encodeFloat m n = scaleFloat n (fromInteger m)
    significand x   = scaleFloat (negate (exponent x)) x
    atan2 y x
      | x > 0                               = atan (y / x)
      | x == 0 && y > 0                     = pi / 2
      | x < 0 && y > 0                      = pi + atan (y / x)
      | (x <= 0 && y < 0)
        || (x < 0 && isNegativeZero y)
        || (isNegativeZero x && isNegativeZero y)
                                            = negate (atan2 (negate y) x)
      | y == 0 && (x < 0 || isNegativeZero x) = pi
      | x == 0 && y == 0                    = y
      | otherwise                           = x + y

-- Standard numeric types.  The data declarations for these types cannot  
-- be expressed directly in Haskell since the constructor lists would be  
-- far too large. 

instance Eq Int where
    (==) = #primIntEq

instance Ord Int where
    x <= y = #primIntLeq x y

instance Num Int where
    (+) = #primIntAdd
    (*) = #primIntMul
    (-) = #primIntSub
    negate x = 0 - x
    abs x = if x < 0 then 0 - x else x
    signum x = if x < 0 then 0 - 1 else if x == 0 then 0 else 1
    fromInteger = #primIntegerToInt

instance Real Int where
    toRational x = x :% 1

-- The #div primitive truncates towards zero, which makes it quot; #mod
-- takes the divisor's sign, which makes it mod.  div rounds down, so it
-- is what is left once mod is taken away, divided exactly.
instance Integral Int where
    quot x y = if y == 0 then divZeroError else #primIntDiv x y
    rem x y = if y == 0 then divZeroError else x - y * #primIntDiv x y
    mod x y = if y == 0 then divZeroError else #primIntMod x y
    div x y = if y == 0 then divZeroError
              else #primIntDiv (x - #primIntMod x y) y
    quotRem x y = (quot x y, rem x y)
    divMod x y = (div x y, mod x y)
    toInteger = #primIntToInteger

-- Double (#85).  Arithmetic is IEEE's: dividing by zero gives an infinity
-- or a NaN.  A NaN is unequal to itself and unordered, so every comparison
-- is given here: the defaults go by compare, which has no answer for one.
instance Eq Double where
    (==) = #primDoubleEq

instance Ord Double where
    (<=) = #primDoubleLeq
    x < y = #primDoubleLeq x y && not (#primDoubleEq x y)
    x >= y = #primDoubleLeq y x
    x > y = #primDoubleLeq y x && not (#primDoubleEq x y)

-- The sign is looked for in the text, as -0.0 has one too.
instance Show Double where
    showsPrec d x = let s = #primDoubleShow x
                    in showParen (d > 6 && head s == '-') (showString s)

-- abs (-0.0) is 0.0, and signum of a zero or a NaN is itself.
instance Num Double where
    (+) = #primDoubleAdd
    (-) = #primDoubleSub
    (*) = #primDoubleMul
    negate = #primDoubleNegate
    abs x = if x == 0.0 then 0.0 else if x < 0.0 then #primDoubleNegate x else x
    signum x = if x > 0.0 then 1.0 else if x < 0.0 then #primDoubleNegate 1.0 else x
    fromInteger n = #primIntToDouble (#primIntegerToInt n)

instance Fractional Double where
    (/) = #primDoubleDiv
    fromRational (x :% y) = #primDoubleDiv (#primIntToDouble x) (#primIntToDouble y)

-- Rational is a Ratio Int until #86, which cannot hold most Doubles: 0.1
-- is really 3602879701896397 % 36028797018963968.  So this is the simplest
-- continued fraction of x that is x again as a Double, 1 % 10 here, or the
-- last whose terms fit.  A Double whose whole part does not fit an Int is
-- an error.
instance Real Double where
    toRational x = if x < 0.0 then negate (doubleToRational (negate x))
                   else doubleToRational x

doubleToRational :: Double -> Rational
doubleToRational x =
    if x < 0.0 - #primIntToDouble #minInt
    then doubleConvergent x x 0 1 1 0
    else error "toRational: a Double out of Int's range"

-- r is what is left of x to expand, and h' % k' and h % k are the last two
-- convergents.  The limit leaves room for rounding in Tagged_32.
doubleConvergent :: Double -> Double -> Int -> Int -> Int -> Int -> Rational
doubleConvergent x r h' k' h k =
    let a     = #primDoubleToInt r
        limit = #primIntToDouble #maxInt / 2.0
        fits p q = r * #primIntToDouble p + #primIntToDouble q < limit
        h2    = a * h + h'
        k2    = a * k + k'
        rest  = r - #primDoubleWhole r
    in if k /= 0 && not (fits h h' && fits k k') then h :% k
       else if rest == 0.0 || #primIntToDouble h2 / #primIntToDouble k2 == x
            then h2 :% k2
       else doubleConvergent x (1.0 / rest) h k h2 k2

-- The whole part wraps if it does not fit an Int, as Int arithmetic does;
-- the fraction is right all the same.
instance RealFrac Double where
    properFraction x = (fromIntegral (#primDoubleToInt x), x - #primDoubleWhole x)
    truncate x = fromIntegral (#primDoubleToInt x)

-- The C library's functions: outside its domain, one gives a NaN.
instance Floating Double where
    pi = 3.141592653589793
    exp = #primDoubleExp
    log = #primDoubleLog
    sqrt = #primDoubleSqrt
    (**) = #primDoublePower
    sin = #primDoubleSin
    cos = #primDoubleCos
    tan = #primDoubleTan
    asin = #primDoubleAsin
    acos = #primDoubleAcos
    atan = #primDoubleAtan
    sinh = #primDoubleSinh
    cosh = #primDoubleCosh
    tanh = #primDoubleTanh
    asinh = #primDoubleAsinh
    acosh = #primDoubleAcosh
    atanh = #primDoubleAtanh

-- An infinity less itself is a NaN, and anything finite is 0.
instance RealFloat Double where
    floatRadix _ = #primIntToInteger 2
    floatDigits _ = #doubleDigits
    floatRange _ = (#doubleMinExponent, #doubleMaxExponent)
    exponent = #primDoubleExponent
    scaleFloat n x = #primDoubleScale x n
    isNaN x = not (#primDoubleEq x x)
    isInfinite x = x == x && x - x /= 0.0
    isDenormalized x = x /= 0.0 && #primDoubleExponent x < #doubleMinExponent
    isNegativeZero x = x == 0.0 && 1.0 / x < 0.0
    isIEEE _ = #doubleDigits == 53
    atan2 = #primDoubleAtan2

-- As in the Report (section 6.3.4): a range goes up to half a step past
-- its limit, so that rounding does not lose the last element.
instance Enum Double where
    succ x = x + 1.0
    pred x = x - 1.0
    toEnum = #primIntToDouble
    fromEnum = #primDoubleToInt
    enumFrom x = iterate (+ 1.0) x
    enumFromThen x y = iterate (+ (y - x)) x
    enumFromTo x z = takeWhile (<= z + 0.5) (iterate (+ 1.0) x)
    enumFromThenTo x y z =
        let step = y - x
            end  = z + step / 2.0
        in takeWhile (if y >= x then (<= end) else (>= end))
                     (iterate (+ step) x)

-- Dividing by zero is an error, as in GHC (#260).  The primitives do not
-- check for it, so every Int division does, before calling them.
divZeroError :: a
divZeroError = error "divide by zero"

even, odd :: Integral a => a -> Bool
even n = rem n 2 == 0
odd n = not (even n)

gcd :: Integral a => a -> a -> a
gcd x y = gcd' (abs x) (abs y)
    where gcd' a b = if b == 0 then a else gcd' b (rem a b)

lcm :: Integral a => a -> a -> a
lcm x y = if x == 0 || y == 0 then 0 else abs (quot x (gcd x y) * y)

-- x ^ n by repeated squaring.
(^) :: (Num a, Integral b) => a -> b -> a
x ^ n = if n < 0 then error "Prelude.^: negative exponent"
        else if n == 0 then 1
        else power x (n - 1) x
    where power b e acc = if e == 0 then acc
                          else if even e then power (b * b) (quot e 2) acc
                          else power b (e - 1) (b * acc)

(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ negate n)

fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral n = fromInteger (toInteger n)

realToFrac :: (Real a, Fractional b) => a -> b
realToFrac x = fromRational (toRational x)

-- Ratios, as in the Report's Ratio module (chapter 12).  Each operation
-- reduces its result to lowest terms with a positive denominator.

ratioReduce :: Integral a => a -> a -> Ratio a
ratioReduce x y =
    if y == 0 then error "Ratio has zero denominator"
    else let d = gcd x y
             s = signum y
         in (quot x d * s) :% (quot y d * s)

instance (Eq a) => Eq (Ratio a) where
    (x :% y) == (x' :% y') = x == x' && y == y'

instance (Integral a) => Ord (Ratio a) where
    (x :% y) <= (x' :% y') = x * y' <= x' * y
    compare (x :% y) (x' :% y') = compare (x * y') (x' * y)

instance (Show a) => Show (Ratio a) where
    showsPrec p (x :% y) =
        showParen (p > 7)
          (showsPrec 8 x . showString " % " . showsPrec 8 y)

instance (Integral a) => Num (Ratio a) where
    (x :% y) + (x' :% y') = ratioReduce (x * y' + x' * y) (y * y')
    (x :% y) - (x' :% y') = ratioReduce (x * y' - x' * y) (y * y')
    (x :% y) * (x' :% y') = ratioReduce (x * x') (y * y')
    negate (x :% y) = negate x :% y
    abs (x :% y) = abs x :% y
    signum (x :% _) = signum x :% 1
    fromInteger n = fromInteger n :% 1

instance (Integral a) => Real (Ratio a) where
    toRational (x :% y) = fromIntegral x :% fromIntegral y

instance (Integral a) => Fractional (Ratio a) where
    (x :% y) / (x' :% y') = ratioReduce (x * y') (y * x')
    recip (x :% y) = ratioReduce y x
    fromRational (x :% y) = ratioReduce (fromIntegral x) (fromIntegral y)

instance (Integral a) => RealFrac (Ratio a) where
    properFraction (x :% y) =
        let qr = quotRem x y
        in (fromIntegral (fst qr), snd qr :% y)

--  An IO action takes the world token and either succeeds, with its
--  result, or fails with an IOError.  Either way it hands on the world
--  token, so the effects that ran before a failure stay in order with
--  whatever handles it (#88).
data IO a = IO (Int -> IOResult a)

data IOResult a = IOSuccess a Int | IOFailure IOError Int

unIO :: IO a -> Int -> IOResult a
unIO (IO f) = f

--  The Report leaves IOError abstract: userError makes one, and show
--  describes it.  Its kinds grow as primitives that can fail arrive.
data IOErrorKind = IOUserError | IOEOFError | IONoSuchThing | IOPermission
  deriving (Eq)

data IOError = MkIOError IOErrorKind [Char]

instance Eq IOError where
    (MkIOError k s) == (MkIOError k' s') = k == k' && s == s'

instance Show IOError where
    show (MkIOError IOUserError s)   = "user error (" ++ s ++ ")"
    show (MkIOError IOEOFError s)    = s ++ ": end of file"
    show (MkIOError IONoSuchThing s) = s ++ ": does not exist"
    show (MkIOError IOPermission s)  = s ++ ": permission denied"

userError :: [Char] -> IOError
userError s = MkIOError IOUserError s

ioError :: IOError -> IO a
ioError e = IO (\w -> IOFailure e w)

--  The Haskell 98 Prelude's catch: it handles the IOErrors an action
--  raises, not error or a failed match, which are bottom.
catch :: IO a -> (IOError -> IO a) -> IO a
catch a h = IO (\w -> case unIO a w of
                         IOFailure e w' -> seq w' (unIO (h e) w')
                         r              -> r)

instance Functor IO where
    fmap f a = do
        x <- a
        return (f x)

-- (<*>) uses Monad IO, whose return is this instance's pure: the two
-- dictionaries refer to each other, and are linked as one recursive group
-- (#130).
instance Applicative IO where
    pure = returnIO
    mf <*> mx = do
        f <- mf
        x <- mx
        return (f x)

instance Monad IO where
    (>>=) = bindIO

returnIO x = IO (\w -> IOSuccess x w)
--  Forcing w' before going on is what makes an action's effects happen
--  when it runs, rather than when runIO forces the last world token at
--  the end: by then, working out a later action may already have failed,
--  and the output before it would be lost (#151).
bindIO a g = IO (\w -> case unIO a w of
                         IOSuccess x w' -> seq w' (unIO (g x) w')
                         IOFailure e w' -> IOFailure e w')

--  return = returnIO
--  (>>=) = bindIO
--  (>>) a b = a >>= \x -> b

mcons :: (Monad m) => m a -> m [a] -> m [a]
mcons p q = p >>= \x -> q >>= \y -> return (x:y)

sequence :: (Monad m) => [m a] -> m [a]
sequence = foldr mcons (return [])

sequence_ :: (Monad m) => [m a] -> m ()
sequence_ = foldr (>>) (return ())

mapM :: (Monad m) => (a -> m b) -> [a] -> m [b]
mapM f as  = sequence (map f as)

mapM_ :: (Monad m) => (a -> m b) -> [a] -> m ()
mapM_ f as = sequence_ (map f as)

(=<<) :: Monad m => (a -> m b) -> m a -> m b
f =<< x = x >>= f

(<$>) :: Functor f => (a -> b) -> f a -> f b
(<$>) = fmap

(<$) :: Functor f => a -> f b -> f a
(<$) = fmap . const

-- Sequence two actions, keeping one result: in base these are
-- Applicative's own methods.
(*>) :: Applicative f => f a -> f b -> f b
a *> b = fmap (const id) a <*> b

(<*) :: Applicative f => f a -> f b -> f a
a <* b = fmap const a <*> b

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f x = if p x then x else until p f (f x)

asTypeOf :: a -> a -> a
asTypeOf = const

putChar :: Char -> IO ()
putChar ch = hPutChar 1 ch

putStr :: [Char] -> IO ()
putStr = mapM_ putChar

putStrLn :: [Char] -> IO ()
putStrLn str = putStr str >> putChar '\n'

print :: Show a => a -> IO ()
print x = putStrLn (show x)

-- Input and files (#89).  A handle is the number the primitives use: 0
-- for standard input, 1 for standard output, and an opened file's own.

type FilePath = String

hPutChar :: Int -> Char -> IO ()
hPutChar h ch = IO (\w -> IOSuccess () (#primPutChar w h ch))

--  The next character from handle h, or Nothing at its end.  The result
--  is only built once the character is read, and bindIO wants the result
--  straight away, so the read happens before whatever follows.
hGetCharMaybe :: Int -> IO (Maybe Char)
hGetCharMaybe h = IO (\w -> let c = #primGetChar w h
                            in seq c (IOSuccess (if c < 0 then Nothing
                                                 else Just (toEnum c))
                                                (w + 1)))

hClose :: Int -> IO ()
hClose h = IO (\w -> IOSuccess () (#primCloseFile w h))

--  Open path for reading (0), writing (1) or appending (2).  The path
--  reaches the machine a character at a time, counted from w - w rather
--  than 0, so that running the same action twice sends it twice.
openFileMode :: FilePath -> Int -> IO Int
openFileMode path mode =
    IO (\w -> let sent = foldl' (\k c -> #primPathChar c k) (w - w) path
                  h    = #primOpenFile (seq sent w) mode
              in seq h (if h >= 0 then IOSuccess h (w + 1)
                        else IOFailure (MkIOError (if h == negate 1
                                                   then IONoSuchThing
                                                   else IOPermission)
                                                  path)
                                       (w + 1)))

--  Run an action only when its result is wanted, as lazy input needs.
--  Its effects are out of sequence with everything else's.
unsafeInterleaveIO :: IO a -> IO a
unsafeInterleaveIO a = IO (\w -> IOSuccess (case unIO a w of
                                               IOSuccess x _ -> x
                                               IOFailure e _ -> error (show e))
                                           w)

--  What is left of handle h, read as it is used.  A file is closed once
--  its end is reached.
lazyRead :: Int -> IO String
lazyRead h = unsafeInterleaveIO
               (hGetCharMaybe h >>= \m -> case m of
                  Nothing -> (if h == 0 then return () else hClose h)
                               >> return []
                  Just c  -> lazyRead h >>= \cs -> return (c : cs))

getChar :: IO Char
getChar = hGetCharMaybe 0 >>= \m -> case m of
            Nothing -> ioError (MkIOError IOEOFError "Prelude.getChar")
            Just c  -> return c

--  A line without its newline.  The end of input ends a line too, but
--  only once something has been read.
getLine :: IO String
getLine = getChar >>= \c -> if c == '\n' then return [] else rest c
    where rest c = getLineRest >>= \cs -> return (c : cs)
          getLineRest = hGetCharMaybe 0 >>= \m -> case m of
                          Nothing -> return []
                          Just c  -> if c == '\n' then return []
                                     else rest c

getContents :: IO String
getContents = lazyRead 0

interact :: (String -> String) -> IO ()
interact f = getContents >>= \s -> putStr (f s)

readFile :: FilePath -> IO String
readFile path = openFileMode path 0 >>= lazyRead

writeFile :: FilePath -> String -> IO ()
writeFile path s = openFileMode path 1 >>= \h -> mapM_ (hPutChar h) s >> hClose h

appendFile :: FilePath -> String -> IO ()
appendFile path s = openFileMode path 2 >>= \h -> mapM_ (hPutChar h) s >> hClose h


--  Runs an action, forcing the final world token so that every effect
--  happens.  An IOError nothing caught is a runtime error, like error.
runIO :: IO a -> a
runIO a = case unIO a 1 of
            IOSuccess x w -> seq w x
            IOFailure e w -> seq w (ioFailure (show e))

--  Like error, but marked, with a code no Char has, as an IOError that
--  nothing caught, so that a host can tell the two apart (#194).
ioFailure :: [Char] -> a
ioFailure s =
  #errorRaise (foldl' (\count c -> #errorChar c count)
                      (#errorChar (#primIntToChar (negate 2)) 0) s)

-- Tuple instances.  The Report asks for them up to size 15 (section
-- 6.1.4); they stop at 7 here because each one adds to the time it
-- takes to load the Prelude, and the larger ones add the most.  The
-- tuple types and constructors themselves go up to 15.  Written to one
-- pattern: fields compare left to right, and bounds are componentwise
-- (section 6.3.7; #181).

thenCmp :: Ordering -> Ordering -> Ordering
thenCmp EQ o = o
thenCmp o  _ = o

instance (Eq a1, Eq a2) => Eq (a1,a2) where
    (x1,x2) == (y1,y2) = x1 == y1 && x2 == y2

instance (Ord a1, Ord a2) => Ord (a1,a2) where
    compare (x1,x2) (y1,y2) = thenCmp (compare x1 y1) (compare x2 y2)

instance (Show a1, Show a2) => Show (a1,a2) where
    show (x1,x2) = "(" ++ show x1 ++ "," ++ show x2 ++ ")"

instance (Eq a1, Eq a2, Eq a3) => Eq (a1,a2,a3) where
    (x1,x2,x3) == (y1,y2,y3) = x1 == y1 && x2 == y2 && x3 == y3

instance (Ord a1, Ord a2, Ord a3) => Ord (a1,a2,a3) where
    compare (x1,x2,x3) (y1,y2,y3) = thenCmp (compare x1 y1) (thenCmp (compare x2 y2) (compare x3 y3))

instance (Show a1, Show a2, Show a3) => Show (a1,a2,a3) where
    show (x1,x2,x3) = "(" ++ show x1 ++ "," ++ show x2 ++ "," ++ show x3 ++ ")"

instance (Eq a1, Eq a2, Eq a3, Eq a4) => Eq (a1,a2,a3,a4) where
    (x1,x2,x3,x4) == (y1,y2,y3,y4) = x1 == y1 && x2 == y2 && x3 == y3 && x4 == y4

instance (Ord a1, Ord a2, Ord a3, Ord a4) => Ord (a1,a2,a3,a4) where
    compare (x1,x2,x3,x4) (y1,y2,y3,y4) = thenCmp (compare x1 y1) (thenCmp (compare x2 y2) (thenCmp (compare x3 y3) (compare x4 y4)))

instance (Show a1, Show a2, Show a3, Show a4) => Show (a1,a2,a3,a4) where
    show (x1,x2,x3,x4) = "(" ++ show x1 ++ "," ++ show x2 ++ "," ++ show x3 ++ "," ++ show x4 ++ ")"

instance (Eq a1, Eq a2, Eq a3, Eq a4, Eq a5) => Eq (a1,a2,a3,a4,a5) where
    (x1,x2,x3,x4,x5) == (y1,y2,y3,y4,y5) = x1 == y1 && x2 == y2 && x3 == y3 && x4 == y4 && x5 == y5

instance (Ord a1, Ord a2, Ord a3, Ord a4, Ord a5) => Ord (a1,a2,a3,a4,a5) where
    compare (x1,x2,x3,x4,x5) (y1,y2,y3,y4,y5) = thenCmp (compare x1 y1) (thenCmp (compare x2 y2) (thenCmp (compare x3 y3) (thenCmp (compare x4 y4) (compare x5 y5))))

instance (Show a1, Show a2, Show a3, Show a4, Show a5) => Show (a1,a2,a3,a4,a5) where
    show (x1,x2,x3,x4,x5) = "(" ++ show x1 ++ "," ++ show x2 ++ "," ++ show x3 ++ "," ++ show x4 ++ "," ++ show x5 ++ ")"

instance (Eq a1, Eq a2, Eq a3, Eq a4, Eq a5, Eq a6) => Eq (a1,a2,a3,a4,a5,a6) where
    (x1,x2,x3,x4,x5,x6) == (y1,y2,y3,y4,y5,y6) = x1 == y1 && x2 == y2 && x3 == y3 && x4 == y4 && x5 == y5 && x6 == y6

instance (Ord a1, Ord a2, Ord a3, Ord a4, Ord a5, Ord a6) => Ord (a1,a2,a3,a4,a5,a6) where
    compare (x1,x2,x3,x4,x5,x6) (y1,y2,y3,y4,y5,y6) = thenCmp (compare x1 y1) (thenCmp (compare x2 y2) (thenCmp (compare x3 y3) (thenCmp (compare x4 y4) (thenCmp (compare x5 y5) (compare x6 y6)))))

instance (Show a1, Show a2, Show a3, Show a4, Show a5, Show a6) => Show (a1,a2,a3,a4,a5,a6) where
    show (x1,x2,x3,x4,x5,x6) = "(" ++ show x1 ++ "," ++ show x2 ++ "," ++ show x3 ++ "," ++ show x4 ++ "," ++ show x5 ++ "," ++ show x6 ++ ")"

instance (Eq a1, Eq a2, Eq a3, Eq a4, Eq a5, Eq a6, Eq a7) => Eq (a1,a2,a3,a4,a5,a6,a7) where
    (x1,x2,x3,x4,x5,x6,x7) == (y1,y2,y3,y4,y5,y6,y7) = x1 == y1 && x2 == y2 && x3 == y3 && x4 == y4 && x5 == y5 && x6 == y6 && x7 == y7

instance (Ord a1, Ord a2, Ord a3, Ord a4, Ord a5, Ord a6, Ord a7) => Ord (a1,a2,a3,a4,a5,a6,a7) where
    compare (x1,x2,x3,x4,x5,x6,x7) (y1,y2,y3,y4,y5,y6,y7) = thenCmp (compare x1 y1) (thenCmp (compare x2 y2) (thenCmp (compare x3 y3) (thenCmp (compare x4 y4) (thenCmp (compare x5 y5) (thenCmp (compare x6 y6) (compare x7 y7))))))

instance (Show a1, Show a2, Show a3, Show a4, Show a5, Show a6, Show a7) => Show (a1,a2,a3,a4,a5,a6,a7) where
    show (x1,x2,x3,x4,x5,x6,x7) = "(" ++ show x1 ++ "," ++ show x2 ++ "," ++ show x3 ++ "," ++ show x4 ++ "," ++ show x5 ++ "," ++ show x6 ++ "," ++ show x7 ++ ")"

instance (Bounded a1, Bounded a2) => Bounded (a1,a2) where
    minBound = (minBound,minBound)
    maxBound = (maxBound,maxBound)

instance (Bounded a1, Bounded a2, Bounded a3) => Bounded (a1,a2,a3) where
    minBound = (minBound,minBound,minBound)
    maxBound = (maxBound,maxBound,maxBound)

instance (Bounded a1, Bounded a2, Bounded a3, Bounded a4) => Bounded (a1,a2,a3,a4) where
    minBound = (minBound,minBound,minBound,minBound)
    maxBound = (maxBound,maxBound,maxBound,maxBound)

instance (Bounded a1, Bounded a2, Bounded a3, Bounded a4, Bounded a5) => Bounded (a1,a2,a3,a4,a5) where
    minBound = (minBound,minBound,minBound,minBound,minBound)
    maxBound = (maxBound,maxBound,maxBound,maxBound,maxBound)

instance (Bounded a1, Bounded a2, Bounded a3, Bounded a4, Bounded a5, Bounded a6) => Bounded (a1,a2,a3,a4,a5,a6) where
    minBound = (minBound,minBound,minBound,minBound,minBound,minBound)
    maxBound = (maxBound,maxBound,maxBound,maxBound,maxBound,maxBound)

instance (Bounded a1, Bounded a2, Bounded a3, Bounded a4, Bounded a5, Bounded a6, Bounded a7) => Bounded (a1,a2,a3,a4,a5,a6,a7) where
    minBound = (minBound,minBound,minBound,minBound,minBound,minBound,minBound)
    maxBound = (maxBound,maxBound,maxBound,maxBound,maxBound,maxBound,maxBound)

-- Read, as in the Haskell 2010 Report (section 6.3.3 and the PreludeText
-- module of chapter 9).  The compiler takes neither list comprehensions
-- nor character and string patterns yet, so a comprehension is written
-- as a do block in the list monad, and a literal pattern as a test.

type ReadS a = String -> [(a, String)]

class Read a where
    readsPrec :: Int -> ReadS a
    readList  :: ReadS [a]

        -- Minimal complete definition: readsPrec

    -- Only class methods and exported names here, as for Show.
    readList = readParen False (\r -> do (tok, s) <- lex r
                                         if tok == "[" then readl s else [])
        where readl s  = (do (tok, t) <- lex s
                             if tok == "]" then [([], t)] else [])
                         ++ (do (x, t) <- reads s
                                (xs, u) <- readl' t
                                return (x : xs, u))
              readl' s = do (tok, t) <- lex s
                            if tok == "]"
                            then [([], t)]
                            else if tok == ","
                            then do (x, u) <- reads t
                                    (xs, v) <- readl' u
                                    return (x : xs, v)
                            else []

reads :: Read a => ReadS a
reads = readsPrec 0

read :: Read a => String -> a
read s = case (do (x, t) <- reads s
                  (tok, rest) <- lex t
                  if null tok && null rest then [x] else []) of
           [x] -> x
           []  -> error "Prelude.read: no parse"
           _   -> error "Prelude.read: ambiguous parse"

readParen :: Bool -> ReadS a -> ReadS a
readParen b g = if b then mandatory else optional
    where optional r  = g r ++ mandatory r
          mandatory r = do s <- readToken "(" r
                           (x, t) <- optional s
                           u <- readToken ")" t
                           return (x, u)

-- What follows tok, when the next lexeme of r is tok.
readToken :: String -> String -> [String]
readToken tok r = do (t, s) <- lex r
                     if t == tok then [s] else []

-- The next lexeme of a string, and the rest of it: Haskell's own lexical
-- syntax, without nested comments.
lex :: ReadS String
lex [] = [([], [])]
lex (c:s)
  | isSpace c     = lex (dropWhile isSpace s)
  | c == '\''     = do (ch, t) <- lexLitChar s
                       if ch /= "'" && startsWith "'" t
                       then [('\'' : ch ++ "'", drop 1 t)]
                       else []
  | c == '"'      = do (str, t) <- lexString s
                       return ('"' : str, t)
  | isSingle c    = [([c], s)]
  | isSymbol c    = [(c : takeWhile isSymbol s, dropWhile isSymbol s)]
  | isAlpha c     = [(c : takeWhile isIdChar s, dropWhile isIdChar s)]
  | isDecDigit c  = do (fe, t) <- lexFracExp (dropWhile isDecDigit s)
                       return (c : takeWhile isDecDigit s ++ fe, t)
  | otherwise     = []
    where isSingle x = x `elem` ",;()[]{}_`"
          isSymbol x = x `elem` "!@#$%&*+./<=>?\\^|:-~"
          isIdChar x = isAlphaNum x || x `elem` "_'"

-- The fraction and exponent of a number, when it has them.
lexFracExp :: ReadS String
lexFracExp s = case s of
                 (p:d:t) -> if p == '.' && isDecDigit d
                            then do (e, u) <- lexExp (dropWhile isDecDigit t)
                                    return ('.' : d : takeWhile isDecDigit t ++ e, u)
                            else lexExp s
                 _       -> lexExp s

lexExp :: ReadS String
lexExp s = case s of
             (e:t) -> if e == 'e' || e == 'E'
                      then case t of
                             (sign:d:u) | (sign == '+' || sign == '-') && isDecDigit d ->
                                 [(e : sign : d : takeWhile isDecDigit u, dropWhile isDecDigit u)]
                             (d:u) | isDecDigit d ->
                                 [(e : d : takeWhile isDecDigit u, dropWhile isDecDigit u)]
                             _ -> [([], s)]
                      else [([], s)]
             _     -> [([], s)]

-- The rest of a string literal after its opening quote, closing quote
-- included.  A gap of white space between backslashes becomes \&.
lexString :: ReadS String
lexString [] = []
lexString (c:s)
  | c == '"'  = [("\"", s)]
  | otherwise = do (ch, t) <- lexStringItem (c:s)
                   (str, u) <- lexString t
                   return (ch ++ str, u)

lexStringItem :: ReadS String
lexStringItem s = case s of
                    (b:c:t) -> if b == '\\' && c == '&'
                               then [("\\&", t)]
                               else if b == '\\' && isSpace c
                               then case dropWhile isSpace t of
                                      (e:u) -> if e == '\\' then [("\\&", u)] else []
                                      []    -> []
                               else lexLitChar s
                    _       -> lexLitChar s

-- One character of a literal, as written: itself, or its escape.
lexLitChar :: ReadS String
lexLitChar [] = []
lexLitChar (c:s)
  | c == '\\' = do (esc, t) <- lexEscape s
                   return ('\\' : esc, t)
  | otherwise = [([c], s)]

lexEscape :: ReadS String
lexEscape [] = []
lexEscape (c:s)
  | c `elem` "abfnrtv\\\"'" = [([c], s)]
  | c == '^'                = case s of
                                (d:t) -> if d >= '@' && d <= '_' then [(['^', d], t)] else []
                                []    -> []
  | isDecDigit c            = [(c : takeWhile isDecDigit s, dropWhile isDecDigit s)]
  | otherwise               = case asciiEscape (c:s) of
                                Just (name, t) -> [(name, t)]
                                Nothing        -> []

-- One character of a literal, read: what it stands for.
readLitChar :: ReadS Char
readLitChar [] = []
readLitChar (c:s)
  | c == '\\' = readEscape s
  | otherwise = [(c, s)]

readEscape :: ReadS Char
readEscape [] = []
readEscape (c:s)
  | c == 'a'     = [('\a', s)]
  | c == 'b'     = [('\b', s)]
  | c == 'f'     = [('\f', s)]
  | c == 'n'     = [('\n', s)]
  | c == 'r'     = [('\r', s)]
  | c == 't'     = [('\t', s)]
  | c == 'v'     = [('\v', s)]
  | c == '\\'    = [('\\', s)]
  | c == '"'     = [('"', s)]
  | c == '\''    = [('\'', s)]
  | c == '^'     = case s of
                     (d:t) -> if d >= '@' && d <= '_'
                              then [(toEnum (fromEnum d - 64), t)]
                              else []
                     []    -> []
  | isDecDigit c = [(toEnum (readDecimal (c : takeWhile isDecDigit s)),
                     dropWhile isDecDigit s)]
  | otherwise    = case asciiEscape (c:s) of
                     Just (name, t) -> [(toEnum (asciiCode name), t)]
                     Nothing        -> []

-- The name of a control character at the start of s, as \SOH or \DEL
-- write it, and what follows it.  SOH comes before SO in asciiTab, so
-- the longer name is tried first.
asciiEscape :: String -> Maybe (String, String)
asciiEscape s = case filter (\name -> startsWith name s) ("DEL" : asciiTab) of
                  (name:_) -> Just (name, drop (length name) s)
                  []       -> Nothing

asciiCode :: String -> Int
asciiCode name = if name == "DEL" then 127 else asciiIndex 0 asciiTab
    where asciiIndex n (a:as) = if a == name then n else asciiIndex (n + 1) as
          asciiIndex n []     = 0

readDecimal :: String -> Int
readDecimal = foldl (\n d -> n * 10 + fromEnum d - 48) 0

startsWith :: String -> String -> Bool
startsWith [] _          = True
startsWith (p:ps) (c:cs) = p == c && startsWith ps cs
startsWith _ []          = False

isSpace :: Char -> Bool
isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f'
            || c == '\v' || c == '\xa0'

isAlpha :: Char -> Bool
isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || isDecDigit c

-- A number with an optional minus sign in front, as reads finds it.
readSigned :: Num a => ReadS a -> ReadS a
readSigned readPos = readParen False read'
    where read' r  = read'' r
                     ++ (do s <- readToken "-" r
                            (x, t) <- read'' s
                            return (negate x, t))
          read'' r = do (str, s) <- lex r
                        (n, rest) <- readPos str
                        if null rest then [(n, s)] else []

readDec :: ReadS Int
readDec s = if null ds then [] else [(readDecimal ds, dropWhile isDecDigit s)]
    where ds = takeWhile isDecDigit s

instance Read Int where
    readsPrec _ = readSigned readDec

-- A Double from a whole lexeme.  lex gives one that starts with a digit
-- only when all of it is a number, whole or not.
readFloat :: ReadS Double
readFloat []        = []
readFloat s@(c:_)
  | isDecDigit c    = [(doubleFromText s, [])]
  | s == "NaN"      = [(0.0 / 0.0, [])]
  | s == "Infinity" = [(1.0 / 0.0, [])]
  | otherwise       = []

-- The characters are sent to the machine one at a time.  Each is evaluated
-- first, in case that reads another Double.
doubleFromText :: String -> Double
doubleFromText s = seq (foldl' (\u c -> seq c u) () s)
                       (#primDoubleRead (foldl' (\k c -> #primDoubleChar c k) 0 s))

instance Read Double where
    readsPrec _ = readSigned readFloat

instance Read Char where
    readsPrec _ = readParen False
                    (\r -> do (tok, t) <- lex r
                              case tok of
                                (q:s) -> if q == '\''
                                         then do (c, rest) <- readLitChar s
                                                 if rest == "'" then [(c, t)] else []
                                         else []
                                []    -> [])

    readList = readParen False
                 (\r -> do (tok, t) <- lex r
                           case tok of
                             (q:s) -> if q == '"'
                                      then do (l, _) <- readString s
                                              [(l, t)]
                                      else []
                             []    -> [])
        where readString s = case s of
                               (c:d:t) -> if c == '\\' && d == '&'
                                          then readString t
                                          else readStringChar s
                               _       -> readStringChar s
              readStringChar s = case s of
                                   (c:t) -> if c == '"'
                                            then [([], t)]
                                            else do (ch, u) <- readLitChar s
                                                    (cs, v) <- readString u
                                                    return (ch : cs, v)
                                   []    -> []

instance (Read a) => Read [a] where
    readsPrec _ = readList

instance Read Bool where
    readsPrec _ = readParen False
                    (\r -> do (tok, t) <- lex r
                              if tok == "True" then [(True, t)]
                              else if tok == "False" then [(False, t)]
                              else [])

instance Read Ordering where
    readsPrec _ = readParen False
                    (\r -> do (tok, t) <- lex r
                              if tok == "LT" then [(LT, t)]
                              else if tok == "EQ" then [(EQ, t)]
                              else if tok == "GT" then [(GT, t)]
                              else [])

instance Read () where
    readsPrec _ = readParen False
                    (\r -> do s <- readToken "(" r
                              t <- readToken ")" s
                              return ((), t))

instance (Read a) => Read (Maybe a) where
    readsPrec d r =
        readParen False (\r -> do t <- readToken "Nothing" r
                                  return (Nothing, t)) r
        ++ readParen (d > 10) (\r -> do t <- readToken "Just" r
                                        (x, u) <- readsPrec 11 t
                                        return (Just x, u)) r

instance (Read a, Read b) => Read (Either a b) where
    readsPrec d r =
        readParen (d > 10) (\r -> do t <- readToken "Left" r
                                     (x, u) <- readsPrec 11 t
                                     return (Left x, u)) r
        ++ readParen (d > 10) (\r -> do t <- readToken "Right" r
                                        (y, u) <- readsPrec 11 t
                                        return (Right y, u)) r

-- A tuple's components, after its opening parenthesis: each followed by
-- a comma, the last by the closing parenthesis.
readComponent :: Read a => String -> String -> [(a, String)]
readComponent close s = do (x, t) <- reads s
                           u <- readToken close t
                           return (x, u)

instance (Read a1, Read a2) => Read (a1,a2) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent ")" s1
                              return ((x1,x2), s2))

instance (Read a1, Read a2, Read a3) => Read (a1,a2,a3) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent "," s1
                              (x3, s3) <- readComponent ")" s2
                              return ((x1,x2,x3), s3))

instance (Read a1, Read a2, Read a3, Read a4) => Read (a1,a2,a3,a4) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent "," s1
                              (x3, s3) <- readComponent "," s2
                              (x4, s4) <- readComponent ")" s3
                              return ((x1,x2,x3,x4), s4))

instance (Read a1, Read a2, Read a3, Read a4, Read a5) => Read (a1,a2,a3,a4,a5) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent "," s1
                              (x3, s3) <- readComponent "," s2
                              (x4, s4) <- readComponent "," s3
                              (x5, s5) <- readComponent ")" s4
                              return ((x1,x2,x3,x4,x5), s5))

instance (Read a1, Read a2, Read a3, Read a4, Read a5, Read a6) => Read (a1,a2,a3,a4,a5,a6) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent "," s1
                              (x3, s3) <- readComponent "," s2
                              (x4, s4) <- readComponent "," s3
                              (x5, s5) <- readComponent "," s4
                              (x6, s6) <- readComponent ")" s5
                              return ((x1,x2,x3,x4,x5,x6), s6))

instance (Read a1, Read a2, Read a3, Read a4, Read a5, Read a6, Read a7) => Read (a1,a2,a3,a4,a5,a6,a7) where
    readsPrec _ = readParen False
                    (\r -> do s0 <- readToken "(" r
                              (x1, s1) <- readComponent "," s0
                              (x2, s2) <- readComponent "," s1
                              (x3, s3) <- readComponent "," s2
                              (x4, s4) <- readComponent "," s3
                              (x5, s5) <- readComponent "," s4
                              (x6, s6) <- readComponent "," s5
                              (x7, s7) <- readComponent ")" s6
                              return ((x1,x2,x3,x4,x5,x6,x7), s7))

-- readIO and readLn read a value from the terminal (#89).  They are here,
-- after class Read, because a signature's context can only name a class
-- already declared.
readIO :: Read a => String -> IO a
readIO s = case (do (x, t) <- reads s
                    (tok, rest) <- lex t
                    if null tok && null rest then [x] else []) of
             [x] -> return x
             []  -> ioError (userError "Prelude.readIO: no parse")
             _   -> ioError (userError "Prelude.readIO: ambiguous parse")

readLn :: Read a => IO a
readLn = getLine >>= readIO
