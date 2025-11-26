module Ast where

data Expr = Plus Expr Expr | Minus Expr Expr | Times Expr Expr | Div Expr Expr
    | Literal Float

-- I wrote these functions below to evaluate simple expression ASTs
-- and to compare two ASTs for structural equality.

eval :: Expr -> Float
-- Your code goes here
eval (Literal x) = x
eval (Plus a b) = eval a + eval b
eval (Minus a b) = eval a - eval b
eval (Times a b) = eval a * eval b
eval (Div a b) = eval a / eval b

-- Evaluate an expression AST and return a Float result.
-- Works with literals and basic binary ops: + - * /

eq :: Expr -> Expr -> Bool
-- Your code goes here
eq (Literal x) (Literal y) = x == y
eq (Plus a1 b1) (Plus a2 b2) = eq a1 a2 && eq b1 b2
eq (Minus a1 b1) (Minus a2 b2) = eq a1 a2 && eq b1 b2
eq (Times a1 b1) (Times a2 b2) = eq a1 a2 && eq b1 b2
eq (Div a1 b1) (Div a2 b2) = eq a1 a2 && eq b1 b2
eq _ _ = False

-- Structural equality for expressions: return True only if the
-- constructors and all sub-expressions match exactly.

-- Should eval to "5.0"
test1 = Plus (Literal 3.0) (Literal 2.0)

-- Should eval to "3.5"
test2 = Plus (Literal 3.0) (Div (Literal 1.0) (Literal 2.0))

-- Should eval to "15.5"
test3 = Plus (Times (Literal 3.0) (Literal 5.0)) (Div (Literal 1.0) (Literal 2.0))

