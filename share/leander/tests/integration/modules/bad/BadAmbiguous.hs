module BadAmbiguous where

-- The type read returns is in neither f's type nor its context, and
-- neither Read nor Show is a numeric class, so it cannot be defaulted:
-- an ambiguous type (Haskell 2010, section 4.3.4; #158).
f :: String -> String
f x = show (read x)
