module Exercise08 where

import Control.Monad.Except
import Control.Monad.Identity
import Control.Monad.Writer

testApp :: (MonadError String m, MonadWriter [Bool] m) => m Int
testApp = do
  tell [True]
  _ <- throwError "bar"
  return 5

stackOne :: Either String (Int, [Bool])
stackOne = runIdentity $ runExceptT $ runWriterT testApp

stackTwo :: (Either String Int, [Bool])
stackTwo = runIdentity $ runWriterT $ runExceptT testApp