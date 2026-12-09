module test_64_unbound_implicit where

--  Bindings with no signature whose bodies name something that is not in
--  scope: each is reported, and the module is rejected rather than
--  failing inside the compiler (#240). A use of a failed binding is not
--  reported again.

noArgs = missingOne

oneArg y = missingTwo

useOfFailed = oneArg 1

main = putStrLn "not run"
