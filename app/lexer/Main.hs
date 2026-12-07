-- # Simple Lexer using ReadP
--
{-# LANGUAGE GHC2024 #-}

module Main 
    ( main
    ) where

import System.Environment
import Lexer.Ex402

main :: IO ()
main =  getArgs 
    >>= phi
    >>= mapM_ print . simpleLexer
    where
        phi = \ case
            []  -> getLine
            a:_ -> readFile a
