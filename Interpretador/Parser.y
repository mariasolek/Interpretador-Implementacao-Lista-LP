{
module Parser where
import Lexer
}

%name parser
%tokentype { Token }
%error { parseError }

%token
    num     { TokNum $$ }
    id      { TokId $$ }
    true    { TokTrue }
    false   { TokFalse }
    '+'     { TokPlus }
    '-'     { TokMinus }
    '*'     { TokMult }
    '=='    { TokEq }
    '<'     { TokLt }
    '&&'    { TokAnd }
    '||'    { TokOr }
    '!'     { TokNot }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    let     { TokLet }
    in      { TokIn }
    '='     { TokAssign }
    '\\'    { TokLambda }
    ':'     { TokColon }
    '->'    { TokArrow }
    ','     { TokComma }
    fst     { TokFst }
    snd     { TokSnd }
    '('     { TokOpenPar }
    ')'     { TokClosePar }
    TInt    { TokTInt }
    TBool   { TokTBool }
    '['     { TokOpenBr }
    ']'     { TokCloseBr }
    '::'    { TokCons }
    null    { TokNull }
    head    { TokHead }
    tail    { TokTail }
    isNull  { TokIsNull }

%nonassoc if then else let in '\\'
%left '||'
%left '&&'
%nonassoc '==' '<'
%right '::'
%left '+' '-'
%left '*'
%right '!' fst snd head tail isNull
%right '->'

%%

Exp : if Exp then Exp else Exp      { If $2 $4 $6 }
    | let id '=' Exp in Exp         { Let $2 $4 $6 }
    | '\\' id ':' Type '->' Exp     { Lam $2 $4 $6 }
    | OrExp                         { $1 }

OrExp : OrExp '||' AndExp           { Or $1 $3 }
      | AndExp                      { $1 }

AndExp : AndExp '&&' RelExp         { And $1 $3 }
       | RelExp                     { $1 }

RelExp : ConsExp '==' ConsExp       { Equal $1 $3 }
       | ConsExp '<' ConsExp        { Lt $1 $3 }
       | ConsExp                    { $1 }

ConsExp : AddExp '::' ConsExp       { Cons $1 $3 }
        | AddExp                    { $1 }

AddExp : AddExp '+' MultExp         { Sum $1 $3 }
       | AddExp '-' MultExp         { Sub $1 $3 }
       | MultExp                    { $1 }

MultExp : MultExp '*' UnaryExp      { Mult $1 $3 }
        | UnaryExp                  { $1 }

UnaryExp : '!' UnaryExp             { Not $2 }
         | fst UnaryExp             { Fst $2 }
         | snd UnaryExp             { Snd $2 }
         | head UnaryExp            { Head $2 }
         | tail UnaryExp            { Tail $2 }
         | isNull UnaryExp          { IsNull $2 }
         | AppExp                   { $1 }

AppExp : AppExp AtomExp             { App $1 $2 }
       | AtomExp                    { $1 }

AtomExp : num                       { Num $1 }
        | true                      { Boolean True }
        | false                     { Boolean False }
        | id                        { Var $1 }
        | null '[' Type ']'          { Null $3 }
        | '(' Exp ',' Exp ')'       { Pair $2 $4 }
        | '(' Exp ')'               { $2 }

Type : Type '->' Type               { TFun $1 $3 }
     | PairType                   { $1 }

PairType : AtomType '*' AtomType    { TPair $1 $3 }
         | AtomType                 { $1 }

AtomType : TInt                     { TInt }
         | TBool                    { TBool }
         | '[' Type ']'             { TList $2 }
         | '(' Type ')'             { $2 }

{
parseError :: [Token] -> a
parseError _ = error "Erro sintatico!"
}