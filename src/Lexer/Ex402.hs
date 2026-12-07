-- # Lexer.Ex402
--
-- ## 言語拡張と`module`宣言
--
{-# LANGUAGE CPP #-}
{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE LambdaCase, MultiWayIf #-}
{-# LANGUAGE NPlusKPatterns #-}
{-# LANGUAGE DataKinds, PolyKinds, NoStarIsType, TypeFamilyDependencies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot, NoFieldSelectors, DuplicateRecordFields #-}
module Lexer.Ex402
    ( Token (..)
    , simpleLexer
    ) where

import Control.Arrow hiding ((+++))
import Data.Char
import Data.Maybe
import Text.ParserCombinators.ReadP
import Debug.Trace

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
    | SPECIAL Char
    deriving (Eq, Show)

simpleLexer :: String -> [Token]
simpleLexer = firstParse . parse rTokens

rTokens :: ReadP [Token]
rTokens = many1 rToken

rToken :: ReadP Token
rToken =  foldr1 phi 
    [rUNDERBAR, rID, rSTRING, rREAL, rSymbol, rEOF]
    where
        phi r r' = (skipSpaces *> r) +++ r' 

rEOF :: ReadP Token
rEOF = EOF <$ (skipSpaces *> eof)

rUNDERBAR :: ReadP Token
rUNDERBAR = UNDERBAR <$ char '_'

rID :: ReadP Token
rID = phi <$> ((:) <$> satisfy isAlpha <*> munch isAlphaNum)
    where
        phi = \ case
            s | s `elem` keywords -> KEYWORD s
              | otherwise         -> ID s

keywords :: [String]
keywords = [ "andalso", "and", "as"
           , "case", "do", "end", "exception"
           , "fn", "fun", "handle", "if", "in"
           , "infix", "infixr", "nonfix", "let", "local"
           , "of", "op", "open", "orelse", "raise", "rec"
           , "then", "use", "val", "while"
           ]

rSTRING :: ReadP Token
rSTRING = STRING <$> between (char '"') (char '"') (munch (/= '"'))

rINT :: ReadP Token
rINT = INT <$> rSignum     

rREAL :: ReadP Token
rREAL = phi <$> rSignum <*> quest rFrac <*> quest rExp 
    where
        phi a b c = case b of
            Nothing -> case c of
                Nothing -> INT a
                _       -> REAL $ concat $ catMaybes [Just a, b, c]
            _       -> REAL $ concat $ catMaybes [Just a, b, c]

rSignum :: ReadP String
rSignum = phi <$> quest (char '~') <*> rNum
    where
      phi s n = maybe id (:) s n

rNum :: ReadP String
rNum = munch1 isDigit

rFrac :: ReadP String
rFrac = (:) <$> char '.' <*> rNum

rExp :: ReadP String
rExp = phi <$> (char 'e' <++ char 'E')
           <*> rSignum
    where
        phi e n = e : n

quest :: ReadP a -> ReadP (Maybe a)
quest p = (Just <$> p) <++ pure Nothing

rSPECIAL :: ReadP Token
rSPECIAL = SPECIAL <$> satisfy (\ c -> (not $ any ($ c) [isAlphaNum, isSpace]))

rSymbol :: ReadP Token
rSymbol = rKeyword3 <++ rKeyword2 <++ rKeyword1 <++ rSPECIAL
    where
        rKeyword3 = DOTS <$ string "..."
        rKeyword2 = ARROW <$ string "=>"
        rKeyword1 = fromJust . (`lookup` symTbl)
                   <$> satisfy (`elem` (".,:=[]_|" :: String))

symTbl  :: [(Char, Token)]
symTbl  = zip symbols 
        [ COMMA, DOT, COLON, SEMICOLON, EQUAL
        , LBRAK, RBRAK, UNDERBAR, VERTICALBAR 
        ]

symbols :: String
symbols = ",.:;=[]_|"

parse :: ReadP a -> String -> [(a, String)]
parse = readP_to_S

firstParse :: [([Token], String)] -> [Token]
firstParse rs =  case [ ts | (ts,"") <- rs ] of
    []   -> error "no parse"
    us:_ -> us

{-
>>> simpleLexer "...."
[DOTS,DOT]
>>> simpleLexer "=>"
[ARROW]
-}
