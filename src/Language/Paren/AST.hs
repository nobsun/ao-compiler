-- # Language.Paren.AST
-- 
-- ## 言語拡張と`module`宣言
-- 
{-# LANGUAGE GHC2024 #-}
module Language.Paren.AST
    (
    ) where

import Data.Function
import Text.ParserCombinators.ReadP
import Prettyprinter

type ParenL = (Paren, Paren)

instance {-# OVERLAPS #-} Show ParenL where
    showsPrec :: Int -> ParenL -> ShowS
    showsPrec _ = \ case
        (ll,lr) -> showsPrec 0 ll . showsPrec 0 lr

instance {-# OVERLAPS #-} Read ParenL where
    readsPrec :: Int -> ReadS ParenL
    readsPrec _ = readP_to_S rParenL

rParenL :: ReadP ParenL
rParenL = (,) <$> rParen <*> rParen

data Paren
    = PAtom
    | PNest Paren
    deriving Eq

instance Show Paren where
    showsPrec :: Int -> Paren -> ShowS
    showsPrec _ = \ case
        PAtom   -> ('<':) . ('>':)
        PNest p -> ('<':) . showsPrec 0 p . ('>':)

instance Read Paren where
    readsPrec :: Int -> ReadS Paren
    readsPrec _ = readP_to_S rParen

rParen :: ReadP Paren
rParen = rAtom <++ rNest

rAtom :: ReadP Paren
rAtom = PAtom <$ string "<>"

rNest :: ReadP Paren
rNest = PNest <$> between (char '<') (char '>') rParen

{-
>>> sample = (PNest PAtom, PAtom) :: ParenL
>>> show sample
"<<>><>"
>>> read (show sample) :: ParenL
<<>><>
>>> sample == read (show sample)
True
-}
