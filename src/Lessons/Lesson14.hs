{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}

module Lessons.Lesson14 where

import Control.Monad.Free (Free (..))
import Control.Monad.Trans.Class (MonadTrans, lift)
import Data.Map as M
import Lessons.Lesson13

p :: Map String a -> Bool
p = M.member "special"

linq :: DataFrame Table
linq = do
  from "t"
  where' p
  select []

-- from :: String -> DataFrame ()
-- from table = Free (From table Pure)

-- select :: [String] -> DataFrame Table
-- select cols = Free (Select cols Pure)

-- where' :: Predicate -> DataFrame ()
-- where' p = Free (Where p Pure)

-- instance Functor f => Monad (Free f) where
--   Pure a >>= f = f a
--   Free m >>= f = Free (fmap (>>= f) m)

-- instance Functor DataFrameAlgebra where
--   fmap :: (a -> b) -> DataFrameAlgebra a -> DataFrameAlgebra b
--   fmap f (From b n) = From b (\a -> f (n a))
--   fmap f (Select c n) = Select c (\a -> f (n a))
--   fmap f (Where p n) = Where p (\a -> f (n a))

linq1 :: Free DataFrameAlgebra Table
linq1 = from "t" >>= (\_ -> where' p >>= (\_ -> select []))

f1 :: p -> Free DataFrameAlgebra Table
f1 = (\_ -> where' p >>= (\_ -> select []))

linq2 :: Free DataFrameAlgebra Table
linq2 = Free (From "t" Pure) >>= f1

linq3 :: Free DataFrameAlgebra Table
linq3 = Free (fmap (>>= f1) (From "t" Pure))

linq4 :: Free DataFrameAlgebra Table
linq4 = Free (From "t" (\a -> (>>= f1) (Pure a)))

linq5 :: Free DataFrameAlgebra Table
linq5 = Free (From "t" (\a -> (Pure a >>= f1)))

linq6 :: Free DataFrameAlgebra Table
linq6 = Free (From "t" (\a -> f1 a))

f2 :: p -> DataFrame Table
f2 = (\_ -> select [])

linq7 :: Free DataFrameAlgebra Table
linq7 = Free (From "t" (\_ -> where' p >>= f2))

linq8 :: Free DataFrameAlgebra Table
linq8 = Free (From "t" (\_ -> Free (Where p Pure) >>= f2))

--   Free m >>= f = Free (fmap (>>= f) m)

linq9 :: Free DataFrameAlgebra Table
linq9 = Free (From "t" (\_ -> Free (fmap (>>= f2) (Where p Pure))))

--   fmap f (Where p n) = Where p (\a -> f (n a))
linq10 :: Free DataFrameAlgebra Table
linq10 = Free (From "t" (\_ -> Free (Where p (\a -> (>>= f2) (Pure a)))))

linq11 :: Free DataFrameAlgebra Table
linq11 = Free (From "t" (\_ -> Free (Where p (\a -> (Pure a) >>= f2))))

linq12 :: Free DataFrameAlgebra Table
linq12 = Free (From "t" (\_ -> Free (Where p (\a -> f2 a))))

linq13 :: Free DataFrameAlgebra Table
linq13 = Free (From "t" (\_ -> Free (Where p (\_ -> select []))))

-- Free (Select cols Pure)
linq14 :: Free DataFrameAlgebra Table
linq14 = Free (From "t" (\_ -> Free (Where p (\_ -> Free (Select [] Pure)))))

class Expr repr where
  lit :: Integer -> repr
  add :: repr -> repr -> repr

instance Expr Integer where
  lit i = i
  add e1 e2 = e1 + e2

instance Expr String where
  lit i = show i
  add e1 e2 = "(" ++ e1 ++ " + " ++ e2 ++ ")"

class ExprMul repr where
  mul :: repr -> repr -> repr

instance ExprMul Integer where
  mul e1 e2 = e1 * e2
