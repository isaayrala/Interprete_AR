module Eval where
import Lang
import qualified Data.Map as Map
import Data.List ((\\), nub,intersect)
import Debug.Trace
import MonadM
import TableOps

------------------------
-- Funcion de Evaluación 
------------------------
-- el manejo de errores es explicado en el informe
-- se delega el trabajo a las funciones del modulo TableOps
eval :: Rel -> EvalAR Table
eval (T s) = do e <- getEnv
                case (Map.lookup s e) of
                  Nothing -> failEval -- el usuario ingresó un nombre de Tabla que no está en el sistema
                  (Just t) -> return t

eval (Select c r) = do
    t <- eval r
    if passCond c t
        then return (select c t)
        else failEval

eval (Proyect l r) = do
    t <- eval r
    let colsTabla = columns t
    -- 1. No se puede proyectar una lista vacía
    -- 2. Todas las columnas pedidas (l) deben existir en la tabla (colsTabla)
    if null l || not (all (`elem` colsTabla) l)
       then failEval 
       else return (proyect l t)

eval (Union rel1 rel2) = do 
  t1 <- eval rel1 
  t2 <- eval rel2
  
  if (length (columns t1)) == (length (columns t2 ))
     && domains t1 == domains t2
     then return (unitables t1 t2)
     else failEval

eval (Dif rel1 rel2) = do 
  t1 <- eval rel1 
  t2 <- eval rel2
  
  if (length (columns t1)) == (length (columns t2 ))
     && domains t1 == domains t2
     then return (diftables t1 t2)
     else failEval

eval (Prod rel1 rel2) = do 
  t <- eval rel1 
  t' <- eval rel2
  return  (multables t t' False)

eval (Rename name rel) = do 
  t <- eval rel
  e <- getEnv
  return  (rename name t)

eval (Intersec rel1 rel2) = eval (Dif rel1 (Dif rel1 rel2)) -- usamos su definición formal

eval (Div rel1 rel2) = do
  t1 <- eval rel1
  t2 <- eval rel2
  
  let cols1 = columns t1
      cols2 = columns t2
      comunes = intersect cols1 cols2

  if not (all (`elem` cols1) cols2)
     then failEval
     else
       case (rows t1, rows t2) of
         (r1:_, r2:_) ->
           if checkDomains comunes r1 r2
              then return (division t1 t2)
              else failEval
         _ -> return (division t1 t2)  -- si alguna está vacía, no podemos invalidar por tipo

eval (NatProd rel1 rel2) = do -- usamos también la definición formal 
  t1 <- eval rel1
  t2 <- eval rel2

  let cols1 = columns t1
      cols2 = columns t2
      i     = intersect cols1 cols2

  case (rows t1, rows t2) of
    ([], _) -> return (multables t1 t2 True)
    (_, []) -> return (multables t1 t2 True)

    (r1:_, r2:_) ->
      if null i
         then return (multables t1 t2 True) -- si no tienen columnas en comun, hacemos el producto tradicional
         else if checkDomains i r1 r2 -- chequeamos si las columnas de la intersección, 
                                      -- tienen el mismo dom en r1 que en r2 
                 then return (prodnat t1 t2)
                 else failEval -- si los dominios de la interseccion no coinciden

eval (Agrup s1 o s2 rel1) = do
  t1 <- eval rel1
  if invalidColumns t1 -- chequeamos que los atributos s1 y s2 sean efectivamente atributos de la tabla rel1
    then failEval 
    else if isnum s2 o t1 -- se chequea que la operación matchee con el dominio del atributo
      then return (agrup [s1] o s2 t1)
      else failEval
  where
    invalidColumns t =
      s1 `notElem` columns t || s2 `notElem` columns t

------------------------
-- FUNCIONES AUXILIARES 
------------------------
isnum :: String -> Op -> Table -> Bool
isnum s op t1 =
  case rows t1 of
    [] -> True  -- no hay nada que invalide el tipo
    (r:_) ->
      case Map.lookup s r of
        Just (VDouble _) -> True
        Just (VString _) ->
          case op of
            COUNT -> True
            _       -> False
        _ -> False

validName :: String -> Map.Map String Table -> Bool
validName s m = case (Map.lookup s m) of 
                  (Just x) -> False
                  Nothing -> True 

passCond :: Cond -> Table -> Bool
passCond (Eq v1 v2) t     = checkVal v1 t 
passCond (InEq v1 v2) t   = checkVal v1 t 
passCond (Geq v1 v2) t    = checkVal v1 t 
passCond (Leq v1 v2) t    = checkVal v1 t 
passCond (Gt v1 v2) t     = checkVal v1 t 
passCond (Lt v1 v2) t     = checkVal v1 t 
passCond (And c1 c2) t    = passCond c1 t && passCond c2 t
passCond (Or c1 c2) t     = passCond c1 t || passCond c2 t

-- Función auxiliar para ver si el valor es válido en esta tabla
checkVal :: Value -> Table -> Bool
checkVal (VCol s) t = s `elem` (columns t) -- <--- ACÁ ESTÁ EL ELEM
checkVal _ _        = True                 -- Si es un VDouble o VString constante, siempre es válido

checkDomains :: [String] -> Row-> Row -> Bool
checkDomains l m1  m2 = foldr (&&) True( map (\i -> checkVals (Map.lookup i m1) (Map.lookup i m2) ) l)

checkVals :: Maybe Value ->Maybe Value -> Bool
checkVals (Just (VDouble _)) (Just (VDouble _))  = True
checkVals (Just (VString _)) (Just (VString _))  = True
checkVals _  _= False
  
domains :: Table -> [String]
domains t =
  case rows t of
    []    -> []
    (r:_) -> map (\col -> inferDomainStr (Map.lookup col r)) (columns t)

inferDomainStr :: Maybe Value -> String
inferDomainStr (Just (VDouble _)) = "Double"
inferDomainStr (Just (VString _)) = "String"
inferDomainStr _ = error "Dominio inválido"