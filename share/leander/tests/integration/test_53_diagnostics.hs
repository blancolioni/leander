module test_53_diagnostics where

--  Two mistakes, each to be reported once, where it is (issue #194).

first :: Int
first = 1 + missingOne

second :: Int
second = 2 * missingTwo
