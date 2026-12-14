module Lexer where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)

type Id = String

data Ty
  = TInt
  | TBool
  | TFun Ty Ty
  | TPair Ty Ty
  | TList Ty
  deriving (Show, Eq)

data Expr
  = Num Int
  | Boolean Bool
  | Sum Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Equal Expr Expr
  | Lt Expr Expr
  | And Expr Expr
  | Or Expr Expr
  | Not Expr
  | If Expr Expr Expr
  | Var Id
  | Lam Id Ty Expr
  | App Expr Expr
  | Let Id Expr Expr
  | Pair Expr Expr
  | Fst Expr
  | Snd Expr
  | Null Ty
  | Cons Expr Expr
  | Head Expr
  | Tail Expr
  | IsNull Expr
  deriving (Show, Eq)

data Token
  = TokNum Int
  | TokTrue
  | TokFalse
  | TokPlus
  | TokMinus
  | TokMult
  | TokEq
  | TokLt
  | TokAnd
  | TokOr
  | TokNot
  | TokIf
  | TokThen
  | TokElse
  | TokLet
  | TokIn
  | TokAssign
  | TokLambda
  | TokColon
  | TokArrow
  | TokComma
  | TokFst
  | TokSnd
  | TokOpenPar
  | TokClosePar
  | TokTInt
  | TokTBool
  | TokId String
  | TokOpenBr
  | TokCloseBr
  | TokCons
  | TokNull
  | TokHead
  | TokTail  
  | TokIsNull
  deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('+':cs) = TokPlus : lexer cs
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('-':cs) = TokMinus : lexer cs
lexer ('*':cs) = TokMult : lexer cs
lexer ('=':'=':cs) = TokEq : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('<':cs) = TokLt : lexer cs
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('!':cs) = TokNot : lexer cs
lexer ('\\':cs) = TokLambda : lexer cs
lexer ('λ':cs) = TokLambda : lexer cs
lexer (':':':':cs) = TokCons : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer (',':cs) = TokComma : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer ('[':cs) = TokOpenBr : lexer cs
lexer (']':cs) = TokCloseBr : lexer cs
lexer (c:cs)
  | isSpace c = lexer cs
  | isDigit c = lexNum (c:cs)
  | isAlpha c || c == '_' = lexIdent (c:cs)
  | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs =
  let (numStr, rest) = span isDigit cs
   in TokNum (read numStr) : lexer rest

lexIdent :: String -> [Token]
lexIdent cs =
  let (ident, rest) = span (\x -> isAlphaNum x || x == '_' || x == '\'') cs
      tok = case ident of
        "true"  -> TokTrue
        "false" -> TokFalse
        "if"    -> TokIf
        "then"  -> TokThen
        "else"  -> TokElse
        "let"   -> TokLet
        "in"    -> TokIn
        "fst"   -> TokFst
        "snd"   -> TokSnd
        "Int"   -> TokTInt
        "Bool"  -> TokTBool
        "null"  -> TokNull
        "head"  -> TokHead
        "tail"  -> TokTail
        "isNull" -> TokIsNull
        _       -> TokId ident
   in tok : lexer rest
        _       -> TokId ident
   in tok : lexer rest
