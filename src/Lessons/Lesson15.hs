{-# LANGUAGE InstanceSigs #-}

module Lessons.Lesson15 where

import Control.Monad.Trans.Class (MonadTrans, lift)

newtype EitherT e m a = EitherT
  { runEitherT :: m (Either e a)
  }

instance (Monad m) => Functor (EitherT e m) where
  fmap :: (a -> b) -> EitherT e m a -> EitherT e m b
  fmap f ea = EitherT $ do
    a <- runEitherT ea
    case a of
      Left e1 -> pure $ Left e1
      Right r -> pure $ Right $ f r

instance (Monad m) => Applicative (EitherT e m) where
  pure :: (Monad m) => a -> EitherT e m a
  pure a = EitherT $ pure $ Right a
  (<*>) :: (Monad m) => EitherT e m (a -> b) -> EitherT e m a -> EitherT e m b
  ef <*> ea = EitherT $ do
    f <- runEitherT ef
    case f of
      Left e1 -> pure $ Left e1
      Right f' -> do
        a <- runEitherT ea
        case a of
          Left e2 -> pure $ Left e2
          Right a' -> pure $ Right $ f' a'

instance (Monad m) => Monad (EitherT e m) where
  (>>=) :: (Monad m) => EitherT e m a -> (a -> EitherT e m b) -> EitherT e m b
  ma >>= k = EitherT $ do
    a <- runEitherT ma
    case a of
      Left e -> pure $ Left e
      Right a' -> runEitherT (k a')

data MyIdentity a = MyIdentity
  { runIdentity :: a
  }

instance Functor MyIdentity where
  fmap f (MyIdentity a) = MyIdentity (f a)

instance Applicative MyIdentity where
  pure :: a -> MyIdentity a
  pure a = MyIdentity a
  (<*>) :: MyIdentity (a -> b) -> MyIdentity a -> MyIdentity b
  (MyIdentity f) <*> (MyIdentity a) = MyIdentity (f a)

instance Monad MyIdentity where
  (>>=) :: MyIdentity a -> (a -> MyIdentity b) -> MyIdentity b
  (MyIdentity a) >>= f = f a

type MyEither a b = EitherT a MyIdentity b

left :: e -> MyEither e a
left e = EitherT $ pure $ Left e

e :: MyEither String Int
e = do
  a <- pure 42
  _ <- left "labas"
  return a
