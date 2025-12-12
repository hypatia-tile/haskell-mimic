module MyMonad.MyMonad where

class MyFunctor f where
  myFmap :: (a -> b) -> f a -> f b
  (<<$) :: a -> f b -> f a
  (<<$) = myFmap . const

class (MyFunctor f) => MyApplicative f where
  myPure :: a -> f a
  myLiftA2 :: (a -> b -> c) -> f a -> f b -> f c

myLiftA :: (MyApplicative f) => (a -> b) -> f a -> f b
myLiftA f = myLiftA2 id (myPure f)

data Page a b = Page
  { dom :: a
  , cod :: b
  }
  deriving (Eq, Show)

instance MyFunctor (Page a) where
  myFmap f (Page d c) = Page d (f c)

testPage :: IO ()
testPage = do
  let p = Page (1 :: Int) "Hello"
  print p
  let f = (++ ", World!")
  print $ myFmap f p
