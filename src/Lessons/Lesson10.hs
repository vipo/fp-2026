{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Lessons.Lesson10 where

import Control.Exception
import Control.Monad.Trans.State.Strict (State, StateT, get, put, runState, runStateT)
import Lessons.Lesson08 (Parser (..), char, digit, empty)

instance Monad Parser where
  (>>=) :: Parser a -> (a -> Parser b) -> Parser b
  ma >>= mf = Parser $ \input ->
    case runParser ma input of
      Left e1 -> Left e1
      Right (a, r1) ->
        case runParser (mf a) r1 of
          Left e2 -> Left e2
          Right v -> Right v

mp :: Parser (Char, Char)
mp = do
  v1 <- digit
  v2 <- digit
  pure (v1, v2)

ap :: Parser (Char, Char)
ap = (,) <$> digit <*> digit

mp' :: Parser (Char, Char)
mp' = do
  v1 <- digit
  v2 <- digit
  _ <- empty
  pure (v1, v2)

ap' :: Parser (Char, Char)
ap' = (\a b _ -> (a, b)) <$> digit <*> digit <*> empty

greet :: String -> IO String
greet n = do
  putStrLn $ "What is your name, " ++ n ++ "?"
  name <- getLine
  pure name

mp'' :: Parser [Char]
mp'' = mapM char ['a', 'b', 'c']

c :: (Exception e) => IO (Either e Integer)
c = try $ return (error "Ooops")
