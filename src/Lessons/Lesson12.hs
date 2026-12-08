{-# LANGUAGE OverloadedStrings #-}

module Lessons.Lesson12 where

import Control.Applicative
import Control.Concurrent.STM
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader
import qualified Data.List as L
import qualified Data.Map as M
import Data.String.Conversions
import Lessons.Lesson11 as L11
import Network.HTTP.Types.Status (status400, status404)
import Web.Scotty.Trans (ActionT, ScottyT, body, defaultOptions, get, json, post, scottyOptsT, status, text)

type Table = [M.Map String String]

data Config = Config
  { tables :: TVar (M.Map String Table),
    counter :: TVar Integer
  }

type ConfigReader = ReaderT Config IO

type App a = ActionT ConfigReader a

data Query
  = Sel String
  | Ins [(String, String)] String
  deriving (Show)

insert :: Parser ()
insert = chari 'i' *> chari 'n' *> chari 's' *> chari 'e' *> chari 'r' *> chari 't' *> pure ()

into :: Parser ()
into = chari 'i' *> chari 'n' *> chari 't' *> chari 'o' *> pure ()

values :: Parser ()
values = chari 'v' *> chari 'a' *> chari 'l' *> chari 'u' *> chari 'e' *> chari 's' *> pure ()

strsInBrackets :: Parser [String]
strsInBrackets = (:) <$> (chari '(' *> L11.identifier) <*> (many (chari ',' *> L11.identifier)) <* chari ')'

query :: Parser Query
query =
  Sel
    <$> ( (select *> some ws *> chari '*')
            *> (many ws *> from *> some ws *> identifier)
        )
    <|> (\tbl cls vls -> Ins (zip cls vls) tbl)
      <$> (insert *> some ws *> into *> some ws *> L11.identifier)
      <*> (some ws *> strsInBrackets)
      <*> (some ws *> values *> some ws *> strsInBrackets)

insertTx :: Config -> [(String, String)] -> String -> STM ()
insertTx c vls tbl = do
  tbls <- readTVar (tables c)
  nextId <- readTVar (counter c)
  writeTVar (counter c) $ nextId + 1
  case L.lookup "id" vls of
    Nothing -> return ()
    Just v -> if 'x' : (show nextId) == v then retry else return ()
  let updated = case M.lookup tbl tbls of
        Nothing -> [M.fromList (vls ++ [("id", show nextId)])]
        Just rows -> (M.fromList (vls ++ [("id", show nextId)])) : rows
  writeTVar (tables c) (M.insert tbl updated tbls)

execute :: Query -> Config -> App ()
execute (Sel tbl) c = do
  tbls <- liftIO $ readTVarIO (tables c)
  case M.lookup tbl tbls of
    Nothing -> status status404 >> (text "table not found")
    Just rows -> json rows
execute (Ins rows tbl) c = liftIO $ atomically (insertTx c rows tbl)

application :: ScottyT ConfigReader ()
application = do
  get "/hello" $ do
    text "hello"
  get "/hi" $ do
    text "hi"
  post "/exec" $ do
    rawBody <- body
    c <- lift $ ask
    case parse query (cs rawBody) of
      (Left e, _) -> status status400 >> (text $ cs $ show e)
      (Right q, _) -> execute q c

main :: IO ()
main = do
  t <-
    newTVarIO $
      M.fromList
        [ ( "table1",
            [ M.fromList [("name", "Vi"), ("surname", "Po")],
              M.fromList [("name", "Va"), ("surname", "Pa")]
            ]
          )
        ]
  c <- newTVarIO 0
  let runIO m = runReaderT m $ Config t c
  scottyOptsT defaultOptions runIO application
