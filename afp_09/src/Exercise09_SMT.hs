module Exercise09_SMT
  ( SmtEncoder,
    SmtException (..),
    runSmtEncoder,
    runSmtSolver,
    smtBIAnswerFromHandle,
    smtAnswerFromHandle,
  )
where

import Abstract_SMT_Encoder
import Control.Exception
import qualified Data.Map as M
import Exercise09_SMT_Answer_Parser
import SMT
import System.IO
import System.Process

-- exception type
data SmtException = SmtException String deriving (Show)

instance Exception SmtException

smtAnswerFromHandle :: Handle -> IO [(String, Integer)]
smtAnswerFromHandle h = do
  inp <- hGetContents h
  case parseAnswer inp of
    Left e -> throw $ SmtException ("Parse error in Z3 output: " ++ e) -- throw new SmtException e
    Right res -> return res

smtBIAnswerFromHandle :: Handle -> IO [(String, Either Bool Integer)]
smtBIAnswerFromHandle h = do
  inp <- hGetContents h
  case parseBIAnswer inp of
    Left e -> throw $ SmtException ("Parse error in Z3 output: " ++ e)
    Right res -> return res

{-
  Task 2.1 (3 points)
  Think of a better interface for the smt-communication with the solver,
  so that the communication with the solver is performed inside this module,
  and not revealed to the user.

  the encoder app might produce something of value a, and from this a one can compute
  via vars the relevant variables
  -}

runSmtSolver ::
  SmtEncoder a ->
  (a -> [SmtVar]) ->
  IO (Maybe (a, M.Map SmtVar (Either Bool Integer)))
runSmtSolver app vars = do
  let (res, smtString) = runSmtEncoder app
      cpConfig = (proc "z3" ["-in"]) {std_in = CreatePipe, std_out = CreatePipe}
  -- create process and save handles for stdin and stdout and process handle
  -- catch IOException from createProcess and rethrow as SmtException
  (Just hSmtIn, Just hSmtOut, _, pHandle) <- catch (createProcess cpConfig) $ \e -> do
    let err = show (e :: IOException)
    throw $ SmtException ("Failed to start z3: " ++ err)
  let ignoreIO action = catch action $ \e -> do
        let _ = e :: IOException
        return ()
      cleanup = do
        -- ignore io exceptions during cleanup to guarantee termination
        ignoreIO $ hPutStrLn hSmtIn "(exit)" >> hFlush hSmtIn
        ignoreIO $ hClose hSmtOut >> hClose hSmtIn
        terminateProcess pHandle
  answer <-
    catches
      -- call main communication function and catch exceptions to cleanup and rethrow
      (communicate res smtString hSmtIn hSmtOut)
      [ Handler $ \e -> do
          -- catch SmtException from smtAnswerFromHandle and rethrow after cleanup
          cleanup
          throwIO (e :: SmtException),
        Handler $ \e -> do
          -- catch IOException outside of cleanup and rethrow as SmtException
          let err = show (e :: IOException)
          cleanup
          throw $ SmtException ("Z3 communication error: " ++ err),
        Handler $ \e -> do
          -- catch any other exception and rethrow after
          cleanup
          throwIO (e :: SomeException)
      ]
  cleanup
  return answer
  where
    communicate res smtString hSmtIn hSmtOut = do
      hPutStrLn hSmtIn smtString >> hFlush hSmtIn
      satStatus <- hGetLine hSmtOut
      if satStatus /= "sat"
        then return Nothing
        else do
          let uniqueVs = M.keys $ M.fromList [(v, ()) | v <- vars res]
          if null uniqueVs
            then return $ Just (res, M.empty)
            else do
              hPutStrLn hSmtIn $ smtRequestValues uniqueVs
              hFlush hSmtIn
              rawModel <- M.fromList <$> smtBIAnswerFromHandle hSmtOut
              let model = M.fromList [(v, rawModel M.! show v) | v <- uniqueVs] -- maps smtVars directly so no "" is needed
              _ <- evaluate (foldr seq () (M.elems model)) -- force evaluation of model to avoid lazy IO issues
              return $ Just (res, model)