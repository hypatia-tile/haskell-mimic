module MyMonad.MyMonad where

import Prelude hiding (
  Applicative,
  Functor,
  fmap,
  liftA2,
  pure,
  (<$),
 )

class Functor f where
  fmap :: (a -> b) -> f a -> f b
  (<$) :: a -> f b -> f a
  (<$) = fmap . const

class (Functor f) => Applicative f where
  pure :: a -> f a
  liftA2 :: (a -> b -> c) -> f a -> f b -> f c

data Page a b = Page
  { dom :: a
  , cod :: b
  }
  deriving (Eq, Show)

instance Functor (Page a) where
  fmap f (Page d c) = Page d (f c)

testPage :: IO ()
testPage = do
  let p = Page (1 :: Int) "Hello"
  print p
  let f = (++ ", World!")
  print $ fmap f p
