module Exercise08_SMT
  ( SmtEncoder,
    runSmtEncoder,
    getNewSmtVariable,
    assertFormula,
  )
where

{- Task 2: Abstract SMT Encoder -}

import Control.Monad.Identity
import Control.Monad.State
import Control.Monad.Writer
import SMT

--- you might need further imports

-- One can hide a monad transformer stack in a newtype, using GeneralizedNewtypeDeriving
-- The example type "ReaderT String IO a" needs to be changed to something suitable!
newtype SmtEncoder a = SmtEncoder (WriterT [SmtStmt] (StateT Int Identity) a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadWriter [SmtStmt],
      MonadState Int
    )

-- ( Functor,
--   Applicative,
--   Monad,
--   MonadReader String,
--   MonadIO
-- )

-- Implement these three functions
assertFormula :: Formula -> SmtEncoder ()
assertFormula f = tell [SmtAssert f]

getNewSmtVariable :: SmtType -> SmtEncoder SmtVar
getNewSmtVariable ty = do
  n <- get
  put (n + 1)
  let v = SmtVar n
  tell [SmtVarDecl ty v]
  return v

runSmtEncoder :: SmtEncoder a -> String
runSmtEncoder (SmtEncoder enc) =
  let ((_, stmts), _) = runIdentity (runStateT (runWriterT enc) 1)
   in showSmt2 stmts

-- afterwards, run smtEncoderTest from module SMT_Encoder_Test
