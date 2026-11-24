{-# LANGUAGE InstanceSigs #-}

module Lessons.Lesson11 where

import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Maybe
import Control.Monad.Trans.State.Strict (State, StateT, get, put, runState, runStateT)
import Data.Aeson
import Data.Char
import Data.List (intersperse, nub, sort)
import Data.Map as M
import Data.Maybe
import Data.Maybe (fromMaybe)
import System.Directory

stateful :: State String Int
stateful = do
  value <- get
  put "I am a new state"
  return $ length value

combined :: State String (Int, Int)
combined = do
  a <- stateful
  b <- stateful
  return (a, b)

combined' :: State String (Int, Int)
combined' = (,) <$> stateful <*> stateful

type Parser' a = State String (Either String a)

parse :: Parser a -> Input -> (Either ErrorMsg a, Input)
parse parser = runState (runExceptT parser)

digit' :: Parser' Char
digit' = do
  input <- get
  case input of
    [] -> return $ Left "Empty input"
    (h : t) ->
      if isDigit h
        then put t >> return (Right h)
        else return (Left "A digit expected")

twoDigits' :: Parser' (Char, Char)
twoDigits' = do
  d1 <- digit'
  d2 <- digit'
  return $ Right ('a', 'b') -- (d1, d2)

type ErrorMsg = String

type Input = String

type Parser a = ExceptT ErrorMsg (State Input) a

digit :: Parser Char
digit = do
  input <- lift get
  case input of
    [] -> throwE "Empty input"
    (h : t) ->
      if isDigit h
        then lift (put t) >> return h
        else throwE "A digit expected"

char :: Char -> Parser Char
char c = do
  input <- lift get
  case input of
    [] -> throwE "Empty input"
    (h : t) ->
      if c == h
        then lift (put t) >> return h
        else throwE $ "Char expected: " ++ [c]

chari :: Char -> Parser Char
chari c = char (toLower c) <|> char (toUpper c)

drop' :: Parser ()
drop' = (\_ _ _ _ -> ()) <$> chari 'D' <*> chari 'R' <*> chari 'O' <*> chari 'P'

drop'' :: Parser ()
drop'' = chari 'D' *> chari 'R' *> chari 'O' *> chari 'P' *> pure ()

from :: Parser ()
from = chari 'F' *> chari 'R' *> chari 'O' *> chari 'M' *> pure ()

table :: Parser ()
table = chari 'T' *> chari 'A' *> chari 'B' *> chari 'L' *> chari 'E' *> pure ()

select :: Parser ()
select = chari 'S' *> chari 'E' *> chari 'L' *> chari 'E' *> chari 'C' *> chari 'T' *> pure ()

ws :: Parser Char
ws = do
  input <- lift get
  case input of
    [] -> throwE "Empty input"
    (h : t) ->
      if isSpace h
        then lift (put t) >> return h
        else throwE $ "Whitespace expected, got: " ++ [h]

letter :: Parser Char
letter = do
  input <- lift get
  case input of
    [] -> throwE "Empty input"
    (h : t) ->
      if isAlpha h
        then lift (put t) >> return h
        else throwE $ "Letter expected, got: " ++ [h]

identifier :: Parser String
identifier = (:) <$> letter <*> many (letter <|> digit)

data Column = All | Named String deriving (Show)

data Statement
  = Select [Column] String
  | Drop String
  deriving (Show)

column :: Parser Column
column = fmap (\_ -> All) (char '*') <|> fmap Named identifier

columns :: Parser [Column]
columns = (:) <$> column <*> many (many ws *> char ',' *> many ws *> column)

statement :: Parser Statement
statement =
  Drop <$> (many ws *> drop'' *> some ws *> table *> some ws *> identifier)
    <|> Select <$> (many ws *> select *> some ws *> columns) <*> (many ws *> from *> some ws *> identifier)

type Weird a = StateT Int (MaybeT IO) a

weird :: Weird (String, Int)
weird = do
  s <- get
  put 41
  m <- lift (lift (getLine))
  liftIO $ putStrLn "Labas"
  put 45
  _ <- lift $ hoistMaybe Nothing -- cancels the computation
  return (m, s)
