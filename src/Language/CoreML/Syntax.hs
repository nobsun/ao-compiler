-- # Language.CoreML.Syntax
-- 
-- ## 言語拡張と`module`宣言
-- 
{-# LANGUAGE GHC2024 #-}
module Language.CoreML.Syntax
    (
    ) where

import Text.ParserCombinators.ReadP
import Prettyprinter

data Prim
    = EQ 
    | ADD
    | SUB
    | MUL
    | DIV
    deriving (Eq,Ord,Enum,Bounded)

data Exp
    = EXPID String
    | INT Int
    | STRINT String
    | TRURE
    | FALSE
    | EXPFN String Exp
    | EXPAPP Exp Exp
    | EXPPAIR Exp Exp
    | EXPPROJ1 Exp
    | EXPPROJ2 Exp
    | EXPPRIM Prim Exp Exp
    | EXPIF Exp Exp Exp
    deriving (Eq)

data Dec
    = VAL String Exp
    | FUN String String Exp
    deriving (Eq)

expToString :: Exp -> String
expToString = undefined

decToString :: Dec -> String
decToString = undefined
