{-# LANGUAGE InstanceSigs #-}

module Lessons.Lesson13 where

import Control.Monad.Free (Free (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.Trans.State.Strict (State, StateT, get, put, runState, runStateT)
import Data.Aeson
import Data.IORef
import Data.List as L
import Data.Map as M
import Data.Maybe
import Data.Set as S

type Row = M.Map String String

type Table = [Row]

type Predicate = Row -> Bool

data DataFrameAlgebra next
  = From String (() -> next)
  | Select [String] (Table -> next)
  | Where Predicate (() -> next)

instance Functor DataFrameAlgebra where
  fmap :: (a -> b) -> DataFrameAlgebra a -> DataFrameAlgebra b
  fmap f (From b n) = From b (\a -> f (n a))
  fmap f (Select c n) = Select c (\a -> f (n a))
  fmap f (Where p n) = Where p (\a -> f (n a))

type DataFrame a = Free DataFrameAlgebra a

from :: String -> DataFrame ()
from table = Free (From table Pure)

select :: [String] -> DataFrame Table
select cols = Free (Select cols Pure)

where' :: Predicate -> DataFrame ()
where' p = Free (Where p Pure)

linq :: DataFrame Table
linq = do
  from "table_1"
  where' (\r -> M.lookup "name" r == Just "Vi")
  where' (\r -> M.member "special" r)
  select ["id", "surname", "foo"]

runIO :: DataFrame a -> IO a
runIO df = do
  r <- newIORef []
  runWithRef df r

runWithRef :: DataFrame a -> IORef Table -> IO a
runWithRef (Pure a) _ = return a
runWithRef (Free step) ref = do
  next <- runStep step
  runWithRef next ref
  where
    runStep :: DataFrameAlgebra a -> IO a
    runStep (From tbl next) = do
      parsed <- eitherDecodeFileStrict ("db/" ++ tbl ++ ".json")
      _ <- case parsed of
        Left e -> error e
        Right r -> writeIORef ref r
      return $ next ()
    runStep (Select col next) = do
      rows <- readIORef ref
      let c = S.fromList col
      return $ next $ L.map (\m -> M.restrictKeys m c) rows
    runStep (Where p next) = do
      rows <- readIORef ref
      writeIORef ref $ L.filter p rows
      return $ next ()

table1 :: Table
table1 =
  [ M.fromList [("id", "0"), ("name", "Va"), ("surname", "Pa"), ("spacial", "")],
    M.fromList [("id", "1"), ("name", "Vi"), ("surname", "Po")],
    M.fromList [("id", "2"), ("name", "Vi"), ("surname", "Pa")],
    M.fromList [("id", "3"), ("name", "Vi"), ("surname", "Pu")],
    M.fromList [("id", "4"), ("name", "Vi"), ("surname", "Pe"), ("special", "")]
  ]

db :: M.Map String Table
db = M.fromList [("table_1", table1)]
