-- # Simple Lexer using ReadP
--
{-# LANGUAGE GHC2024 #-}

module Main 
    ( main
    ) where

import System.Environment
import Lexer.AlexSimple

main :: IO ()
main =  getArgs 
    >>= phi
    >>= mapM_ print . init . alexSimpleLexer
    where
        phi = \ case
            []  -> getContents
            a:_ -> readFile a
