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

-- -> Left "bar"

stackTwo :: (Either String Int, [Bool])
stackTwo = runIdentity $ runWriterT $ runExceptT testApp

-- (Left "bar",[True])

{--
- stackOne: runWriterT returns a value of type m (a, w), where a is the result and w is the log. ExceptT wraps m (Either e a) and runExceptT unwraps it back to m (Either e a).
    Since runWriterT is applied first, the (a, w) pair ends up wrapped inside Either, so when an error occuurs, the log is lost and only the error is returned.
- stackTwo: runExceptT returns a value of type m (Either e a), where e is the error and a is the result. Since the monad lives outside of Either,
    the log is preserved even if an error occurs. The result is wrapped in Either, but the log is still available.
--}