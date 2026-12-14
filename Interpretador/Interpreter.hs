module Interpreter where

import Lexer

subst :: Expr -> Id -> Expr -> Expr
subst (Var y) x v
  | x == y    = v
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v)
subst (Lam y t body) x v
  | x == y    = Lam y t body
  | otherwise = Lam y t (subst body x v)
subst (Sum e1 e2) x v   = Sum (subst e1 x v) (subst e2 x v)
subst (Sub e1 e2) x v   = Sub (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v  = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (Lt e1 e2) x v    = Lt (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v   = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v    = Or (subst e1 x v) (subst e2 x v)
subst (Not e) x v       = Not (subst e x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Pair e1 e2) x v  = Pair (subst e1 x v) (subst e2 x v)
subst (Fst e) x v       = Fst (subst e x v)
subst (Snd e) x v       = Snd (subst e x v)
subst (Null t) _ _      = Null t
subst (Cons h t) x v    = Cons (subst h x v) (subst t x v)
subst (Head e) x v      = Head (subst e x v)
subst (Tail e) x v      = Tail (subst e x v)
subst (IsNull e) x v    = IsNull (subst e x v)
subst (Let y e1 e2) x v
  | x == y    = Let y (subst e1 x v) e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst e _ _ = e

isValue :: Expr -> Bool
isValue (Num _)       = True
isValue (Boolean _)   = True
isValue (Lam _ _ _)   = True
isValue (Null _)      = True
isValue (Pair e1 e2)  = isValue e1 && isValue e2
isValue (Cons h t)    = isValue h && isValue t
isValue _             = False

step :: Expr -> Expr
-- Let (call-by-value)
step (Let x e1 e2)
  | isValue e1 = subst e2 x e1
  | otherwise  = Let x (step e1) e2

-- Aplicacao lambda (call-by-value)
step (App (Lam x t body) arg)
  | isValue arg = subst body x arg
  | otherwise   = App (Lam x t body) (step arg)
step (App e1 e2)
  | not (isValue e1) = App (step e1) e2
  | otherwise        = App e1 (step e2)

-- Aritmetica
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2)       = Sum (Num n1) (step e2)
step (Sum e1 e2)             = Sum (step e1) e2

step (Sub (Num n1) (Num n2)) = Num (n1 - n2)
step (Sub (Num n1) e2)       = Sub (Num n1) (step e2)
step (Sub e1 e2)             = Sub (step e1) e2

step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2)       = Mult (Num n1) (step e2)
step (Mult e1 e2)             = Mult (step e1) e2

-- Relacionais
step (Equal (Num n1) (Num n2)) = Boolean (n1 == n2)
step (Equal (Num n1) e2)       = Equal (Num n1) (step e2)
step (Equal e1 e2)             = Equal (step e1) e2

step (Lt (Num n1) (Num n2)) = Boolean (n1 < n2)
step (Lt (Num n1) e2)       = Lt (Num n1) (step e2)
step (Lt e1 e2)             = Lt (step e1) e2

-- Booleanos
step (And (Boolean b1) (Boolean b2)) = Boolean (b1 && b2)
step (And (Boolean b1) e2)           = And (Boolean b1) (step e2)
step (And e1 e2)                     = And (step e1) e2

step (Or (Boolean b1) (Boolean b2)) = Boolean (b1 || b2)
step (Or (Boolean b1) e2)           = Or (Boolean b1) (step e2)
step (Or e1 e2)                     = Or (step e1) e2

step (Not (Boolean b)) = Boolean (not b)
step (Not e)           = Not (step e)

-- Condicional
step (If (Boolean True) eThen _)  = eThen
step (If (Boolean False) _ eElse) = eElse
step (If cond eThen eElse)        = If (step cond) eThen eElse

-- Pares
step (Pair e1 e2)
  | not (isValue e1) = Pair (step e1) e2
  | not (isValue e2) = Pair e1 (step e2)
  | otherwise        = Pair e1 e2

step (Fst (Pair v1 v2))
  | isValue v1 && isValue v2 = v1
step (Fst e) = Fst (step e)

step (Snd (Pair v1 v2))
  | isValue v1 && isValue v2 = v2
step (Snd e) = Snd (step e)

-- Listas
step (Cons h t)
  | not (isValue h) = Cons (step h) t
  | not (isValue t) = Cons h (step t)
  | otherwise       = Cons h t

step (IsNull (Null _))   = Boolean True
step (IsNull (Cons h t))
  | isValue h && isValue t = Boolean False
step (IsNull e)          = IsNull (step e)

step (Head (Cons h t))
  | isValue h && isValue t = h
step (Head (Null _)) = error "Error: head is undefined for an empty list"
step (Head e)        = Head (step e)

step (Tail (Cons h t))
  | isValue h && isValue t = t
step (Tail (Null _)) = error "Error: tail is undefined for an empty list"
step (Tail e)        = Tail (step e)

step e = e

execute :: Expr -> [Expr]
execute e
  | step e == e = [e]
  | otherwise   = e : execute (step e)

eval :: Expr -> Expr
eval = last . execute