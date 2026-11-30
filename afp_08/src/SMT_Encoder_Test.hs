module SMT_Encoder_Test where

import SMT
import Exercise08_SMT

smtEncoderTest :: IO ()
smtEncoderTest = putStrLn $ runSmtEncoder $ do
   b <- getNewSmtVariable SmtBool
   c <- getNewSmtVariable SmtBool
   x <- getNewSmtVariable SmtInt
   let f1 = Gt (IAVar x) (IAConst 5)
   let f2 = disj [BoolVar b, f1]
   assertFormula f2
   assertFormula (Equiv (BoolVar c) f2)

