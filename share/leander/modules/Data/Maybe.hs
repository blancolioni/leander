module Data.Maybe
  ( Maybe(..), maybe, fromMaybe, fromJust, isJust, isNothing,
    catMaybes, mapMaybe, listToMaybe, maybeToList
  ) where

--  The Maybe utilities of the Haskell 2010 report, chapter 21.

fromMaybe :: a -> Maybe a -> a
fromMaybe d m = maybe d id m

fromJust :: Maybe a -> a
fromJust (Just x) = x
fromJust Nothing  = error "Data.Maybe.fromJust: Nothing"

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing  = False

isNothing :: Maybe a -> Bool
isNothing m = not (isJust m)

catMaybes :: [Maybe a] -> [a]
catMaybes ms = [x | Just x <- ms]

mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe f xs = catMaybes (map f xs)

listToMaybe :: [a] -> Maybe a
listToMaybe []    = Nothing
listToMaybe (x:_) = Just x

maybeToList :: Maybe a -> [a]
maybeToList Nothing  = []
maybeToList (Just x) = [x]
