module test_57_section_precedence where

--  (1 + 2 *) would be 1 + (2 * x), not (1 + 2) * x: not a section.

lsBad = (1 * 2 +) 3 + (1 + 2 *) 3
