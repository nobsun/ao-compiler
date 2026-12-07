-- # ParserCombinator
-- 構文解析結合子
{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE LambdaCase, MultiWayIf #-}
{-# LANGUAGE NPlusKPatterns #-}
{-# LANGUAGE DataKinds, PolyKinds, NoStarIsType, TypeFamilyDependencies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot, NoFieldSelectors, DuplicateRecordFields #-}

module ParserCombinator
    ( Parser (..)
    ) where

import Control.Arrow

{- $setup
>>> :set -XOverloadedStrings
-}

newtype Parser tok a = Parser
    { runParser :: [tok] -> [(a, [tok])]
    }

instance Functor (Parser tok) where
    fmap :: (a -> b) -> Parser tok a -> Parser tok b
    fmap f (Parser phi) = Parser $ \ s ->
        first f <$> phi s

instance Applicative (Parser tok) where
    pure :: a -> Parser tok a
    pure x = Parser $ \ s -> [(x, s)]
    (<*>) :: Parser tok (a -> b) -> Parser tok a -> Parser tok b
    f <*> x = Parser $ \ s ->
        f.runParser s  >>= \ (f',s')  ->
        x.runParser s' >>= \ (x',s'') ->
        pure (f' x', s'')
            
instance Monad (Parser tok) where
    (>>=) :: Parser tok a -> (a -> Parser tok b) -> Parser tok b
    x >>= f = Parser $ \ s ->
        x.runParser s >>= \ (x',s') -> (f x').runParser s'
