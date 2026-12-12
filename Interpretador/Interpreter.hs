module Interpreter where

import Lexer
import Parser

subst :: Expr -> Id -> Expr -> Expr 
subst (Var y) x v 
  | x == y    = v 
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v) 
subst (Lam y t body) x v 
  | x == y = Lam y t body 
  | otherwise = Lam y t (subst body x v)
subst (Sum e1 e2) x v = Sum (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Cons h t) x v = Cons (subst h x v) (subst t x v)
subst (Head e) x v   = Head (subst e x v)
subst (Tail e) x v   = Tail (subst e x v)
subst (IsNull e) x v = IsNull (subst e x v)
subst (Sub e1 e2) x v  = Sub (subst e1 x v) (subst e2 x v)
subst (Lt e1 e2) x v   = Lt (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v  = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v   = Or (subst e1 x v) (subst e2 x v)
subst (Not e) x v      = Not (subst e x v)
subst (Pair e1 e2) x v = Pair (subst e1 x v) (subst e2 x v)
subst (Fst e) x v      = Fst (subst e x v)
subst (Snd e) x v      = Snd (subst e x v)
subst (Let y e1 e2) x v
  | x == y    = Let y (subst e1 x v) e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst e _ _ = e 

eval :: Expr -> Int 
eval (Num n) = n 
eval (Sum e1 e2) = 
    let v1 = eval e1 
        v2 = eval e2 
      in v1 + v2 
eval (Mult e1 e2) = 
    let v1 = eval e1 
        v2 = eval e2 
      in v1 * v2 

step :: Expr -> Expr 
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2) = 
    let e2' = step e2 
     in Sum (Num n1) e2' 
step (Sum e1 e2) = 
    let e1' = step e1 
     in Sum e1' e2 
step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2) = 
    let e2' = step e2 
     in Mult (Num n1) e2' 
step (Mult e1 e2) = 
    let e1' = step e1 
     in Mult e1' e2 
step (App (Lam x t body) arg) = subst body x arg
step (App e1 e2) = App (step e1) e2
step (Cons h t)
  | not (isValue h) = Cons (step h) t
  | not (isValue t) = Cons h (step t)
  | otherwise       = Cons h t
step (IsNull (Null _))   = Boolean True
step (IsNull (Cons _ _)) = Boolean False
step (IsNull e)          = IsNull (step e)
step (Head (Cons h t)) | isValue h && isValue t = h
step (Head (Null _)) = error "Error: head is undefined for an empty list"
step (Head e)        = Head (step e)
step (Tail (Cons h t)) | isValue h && isValue t = t
step (Tail (Null _)) = error "Error: tail is undefined for an empty list"
step (Tail e)        = Tail (step e)
step (Sub (Num n1) (Num n2)) = Num (n1 - n2)
step (Sub (Num n1) e2) = Sub (Num n1) (step e2)
step (Sub e1 e2) = Sub (step e1) e2
step e = e 

isValue :: Expr -> Bool
isValue (Num _)     = True
isValue (Boolean _) = True
isValue (Lam _ _ _) = True
isValue (Null _)    = True
isValue (Cons h t)  = isValue h && isValue t
isValue _           = False

execute :: Expr -> [Expr]
execute e | step e == e = [e] 
          | otherwise   = e : execute (step e) 