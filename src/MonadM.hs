module MonadM where 
import Lang 
import Control.Monad (liftM, ap)
import Data.Map as Map

-- definimos nuestra Monada para el evaluador
-- nos da acceso al elemento principal para evaluar una consulta:
-- las tablas cargadas en nuestro "sistema"
-- usamos Maybe para permitir errores en la consulta
newtype EvalAR a = EvalAR 
  { runEval :: Env -> Maybe a }

instance Monad EvalAR where
  return t = EvalAR $ \_ -> Just t
  m >>= f = EvalAR $ \env ->
    case runEval m env of
      Just t -> runEval (f t) env
      Nothing -> Nothing

instance Applicative EvalAR where
  pure x = EvalAR $ \_ -> Just x
  
  (<*>) f x = EvalAR $ \env ->
    case runEval f env of
      Nothing -> Nothing
      Just g ->
        case runEval x env of
          Nothing -> Nothing
          Just v -> Just (g v)  
 
instance Functor EvalAR where
  fmap = liftM

------------------------------------
-- Funciones auxiliares
------------------------------------
getEnv :: EvalAR Env 
getEnv = EvalAR $ \env -> Just env  

failEval :: EvalAR a
failEval = EvalAR (\_ -> Nothing)

