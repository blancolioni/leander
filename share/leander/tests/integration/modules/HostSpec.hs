module HostSpec where
-- A host's binding specification (ADR 0004): one synonym for each kind of
-- export the host calls, which a script imports to state its exports'
-- types.

type Place = (Int, Int, Int, Int, Int)

type Layout = Int -> Int -> Int -> Int -> Int -> [Place]

type OnKey = Int -> Int -> IO ()
