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
  { tables :: M.Map String Table
  }

type ConfigReader = ReaderT Config IO

type App a = ActionT ConfigReader a

application :: ScottyT ConfigReader ()
application = do
  get "/hello" $ do
    text "hello"
  get "/hi" $ do
    text "hi"

main :: IO ()
main = do
  let t =
        M.fromList
          [ ( "table1",
              [ M.fromList [("name", "Vi"), ("surname", "Po")],
                M.fromList [("name", "Va"), ("surname", "Pa")]
              ]
            )
          ]
  let runIO m = runReaderT m $ Config t
  scottyOptsT defaultOptions runIO application
