module Exercise08_SMT(
  SmtEncoder, 
  runSmtEncoder,
  getNewSmtVariable,
  assertFormula) where

{- Task 2: Abstract SMT Encoder -}

import Control.Monad.Reader
import SMT


--- you might need further imports


-- One can hide a monad transformer stack in a newtype, using GeneralizedNewtypeDeriving
-- The example type "ReaderT String IO a" needs to be changed to something suitable!
newtype SmtEncoder a = SmtEncoder (ReaderT String IO a)
  deriving (Functor, Applicative, Monad, 
     MonadReader String, MonadIO)

-- Implement these three functions
assertFormula :: Formula -> SmtEncoder ()
assertFormula = undefined

getNewSmtVariable :: SmtType -> SmtEncoder SmtVar
getNewSmtVariable = undefined

runSmtEncoder :: SmtEncoder a -> String
runSmtEncoder = undefined "use" showSmt2 "and various runMonad(T)-functions"

-- afterwards, run smtEncoderTest from module SMT_Encoder_Test
