{
module Lexer.AlexSimple
    ( alexSimpleLexer
    ) where
}

%wrapper "basic"

$digit = [0-9]
$alpha = [a-zA-Z]
$alphanum = [$alpha $digit]

@id = $alpha $alphanum*
@num = $digit+
@int = (\-?) @num
@frac = \. @num
@exp = [eE] (\-?) @num
@real = (\-?) @num @frac? @exp?

tokens :-

  $white+           ;
  \"[^\"]*\"        {\ s -> STRING (trim s) }
  \,                {\ _ -> COMMA }
  \.\.\.            {\ _ -> DOTS }
  \.                {\ _ -> DOT }
  \:                {\ _ -> COLON }
  \;                {\ _ -> SEMICOLON }
  \=\>              {\ _ -> ARROW }
  \=                {\ _ -> EQUAL }
  \[                {\ _ -> LBRAK }
  \]                {\ _ -> RBRAK }
  \_                {\ _ -> UNDERBAR }
  \|                {\ _ -> VERTICALBAR }
  @id               {\ s -> ID s}
  @real             {\ s -> REAL s}
  @int              {\ s -> INT s}
  .                 {\ s -> SPECIAL s}

{
data Token
    = EOF
    | COMMA
    | DOT
    | DOTS
    | COLON
    | SEMICOLON
    | EQUAL
    | ARROW
    | LBRAK
    | RBRAK
    | UNDERBAR
    | VERTICALBAR
    | ID String
    | KEYWORD String
    | STRING String
    | INT String
    | REAL String
    | SYMBOL String
    | SPECIAL String
    deriving Eq

instance Show Token where
    show = \ case
        EOF     -> "EOF"
        COMMA   -> "COMMA"
        DOT     -> "DOT"
        DOTS    -> "DOTS"
        COLON   -> "COLON"
        SEMICOLON -> "SEMICOLON"
        EQUAL     -> "EQUAL"
        ARROW     -> "ARROW"
        LBRAK     -> "LBRAK"
        RBRAK     -> "RBRAK"
        UNDERBAR  -> "UNDERBAR"
        VERTICALBAR -> "VERTICALBAR"
        ID s        -> unwords ["ID", s]
        KEYWORD kw  -> unwords ["KEYWORD", kw]
        STRING s    -> unwords ["STRINT", show s]
        INT n       -> unwords ["INT", n]
        REAL r      -> unwords ["REAL", r]
        SYMBOL symb -> unwords ["SYMBOL", symb]
        SPECIAL sp  -> unwords ["SPECIAL", sp]

trim :: String -> String
trim = reverse . drop 1 . reverse . drop 1

alexSimpleLexer :: String -> [Token]
alexSimpleLexer = alexScanTokens

alexEOF :: Alex Token
alexEOF = return EOF
}