-- # Parser
-- 字句解析
{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE LambdaCase, MultiWayIf #-}
{-# LANGUAGE NPlusKPatterns #-}
{-# LANGUAGE DataKinds, PolyKinds, NoStarIsType, TypeFamilyDependencies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot, NoFieldSelectors, DuplicateRecordFields #-}

module Parser
    ( 
    ) where

import Control.Arrow
import Control.Monad.State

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
        [ (f' x', s'') | (f', s') <- f.runParser s
                       , (x',s'') <- x.runParser s' ]
            
instance Monad (Parser tok) where
    (>>=) :: Parser tok a -> (a -> Parser tok b) -> Parser tok b
    x >>= f = Parser $ \ s ->
        [ (y', s'') | (x',s')  <- x.runParser s
                    , (y',s'') <- (f x').runParser s' ]
        
