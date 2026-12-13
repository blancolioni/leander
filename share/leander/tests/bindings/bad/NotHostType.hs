-- A kind's type must be one a host can exchange.
module NotHostType where

type Lookup = Int -> Maybe Int
