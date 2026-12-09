module test_66_expression_signature_general where

--  A signature more general than its expression is a type error (#196).

tooGeneral = ((\x -> x) :: a -> b) 1
