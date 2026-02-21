module TableOps where
import Lang 
import qualified Data.Map as Map
import Data.List ((\\), nub,intersect)

prodnat :: Table -> Table -> Table
prodnat t1 t2 = 
  let
    cols1 = columns t1
    cols2 = columns t2
    u     = nub (cols1 ++ cols2)
    i     = intersect cols1 cols2
    a     = armarpred i (name t1) (name t2)
    p     = multables t1 t2 True
    s     = select a p
  in proyect u s
           
division :: Table -> Table -> Table
division t1 t2 =
  let
    cols1 = columns t1
    cols2 = columns t2
    rest  = cols1 \\ cols2
		
    p1    = proyect rest t1
    p3    = multables p1 t2 False
    d1    = diftables p3 t1
    p2    = proyect rest d1
	in diftables p1 p2

select :: Cond -> Table -> Table
select c t = 
      Table {
            name = (name t),
            columns = columns t,
            rows = filter (\f -> evalcond c f) (rows t)
      }

proyect :: [String] -> Table -> Table
proyect keys t = 
      Table {
            name = (name t),
            columns = intersect (columns t) keys,
            rows = nub (map (\m -> foldr Map.delete m ((columns t)\\keys)) (rows t))
      }

unitables t1 t2 = t1 { rows = nub (rows t1 ++ alinear t1 t2) }

diftables t1 t2 = t1 { rows = rows t1 \\ alinear t1 t2 }

multables t1 t2 b = 
	if (null i) then
    Table {
        name = (name t1)++"P"++(name t2),
        columns = columns t1 ++ columns t2,
        rows = concatMap (\r1 -> map (\r2 -> Map.union r1 r2) (rows t2)) (rows t1)
    }
	else 
		Table {
			name = (name t1)++"P"++(name t2),
			columns = (renamecol (columns t1) (name t1) i) ++ renamecol (columns t2) (name t2) i,
			rows = concatMap (\row1 -> map (\row2 -> Map.union row1 row2) r2) r1
    }
   
  where
    i  = intersect (columns t1) (columns t2)
    r1 = renombrarFilas t1 i
    r2 = renombrarFilas t2 i

rename s t =
      Table {
            name = s,
            columns = map (\c -> new ++ c) (columns t),
            rows = map renameRow (rows t) 
      }
      where 
        new = s ++ "."
        renameRow r = Map.fromList [ (new ++ k, v) | (k, v) <- Map.toList r ]

agrup :: [String] -> Op -> String -> Table -> Table
agrup l o aggCol t = 
  let
    -- PASO 1: Proyectar las claves únicas (p)
    claves = proyect l t
    
    -- PASO 2 y 3: Para cada fila de las claves, aplicar Select y calcular
    nuevasRows = map (\filaClave ->
        -- s = select (carrera == valor) tabla
        -- Aquí armarpred te sirve para crear el filtro dinámicamente
        let 
          predicado = armarFiltroExacto l filaClave 
          tablaGrupo = select predicado t
          
          -- Extraer los valores de la columna a promediar
          result = manejar o aggCol tablaGrupo
          
          -- Unir la clave con el resultado
        in Map.insert ((pasaraString o) ++ aggCol) result filaClave
      ) (rows claves)
  in 
    Table {
      name = "GroupBy_" ++ (name t),
      columns = l ++ [(pasaraString o)++ aggCol],
      rows = nuevasRows
    }

-----------------------
-- FUNCIONES AUXILIARES 
-----------------------
armarpred :: [String] -> String -> String -> Cond
-- va a tomar una lista de atributos y los nombres de las tablas
-- debe armar todos and
-- r.atributoi = s.atributoi
armarpred [x] n1 n2 =  (Eq (VCol (n1++"." ++x)) (VCol (n2++"."++x)))
armarpred (x:xs) n1 n2 = (And (Eq (VCol (n1++"." ++x)) (VCol (n2++"."++x))) (armarpred xs n1 n2))

resolve :: Map.Map String Value -> Value -> Maybe Value
resolve env (VCol c) = Map.lookup c env
resolve _   v        = Just v

compareVals
  :: (Value -> Value -> Bool)
  -> Value
  -> Value
  -> Map.Map String Value
  -> Bool
compareVals op v1 v2 env =
  case (resolve env v1, resolve env v2) of
    (Just r1, Just r2) -> op r1 r2
    _                  -> False

evalcond :: Cond -> Map.Map String Value -> Bool
evalcond (Eq v1 v2)   env = compareVals (==) v1 v2 env
evalcond (InEq v1 v2) env = compareVals (/=) v1 v2 env
evalcond (Geq v1 v2)  env = compareVals (>=) v1 v2 env
evalcond (Gt v1 v2)   env = compareVals (>)  v1 v2 env
evalcond (Lt v1 v2)   env = compareVals (<)  v1 v2 env
evalcond (Leq v1 v2)  env = compareVals (<=) v1 v2 env
evalcond (And c1 c2)  env = evalcond c1 env && evalcond c2 env
evalcond (Or c1 c2)   env = evalcond c1 env || evalcond c2 env

renombrarFilas :: Table -> [String] -> [Map.Map String Value]
renombrarFilas t comunes =
  map renameRow (rows t)
  where
    n = name t
    renameRow r =
      Map.fromList
        [ (if k `elem` comunes then n ++ "." ++ k else k, v)
        | (k, v) <- Map.toList r
        ]

renamecol :: [String] -> String -> [String] -> [String]
renamecol l n c = map (\s -> if s `elem` c then n++"."++s else s) l

armarFiltroExacto :: [String] -> Map.Map String Value -> Cond
armarFiltroExacto [] _ = error "imposible"
armarFiltroExacto [x] m =
  let Just val = Map.lookup x m
  in Eq (VCol x) val

armarFiltroExacto (x:xs) m =
  let Just val = Map.lookup x m
  in And (Eq (VCol x) val) (armarFiltroExacto xs m)

extraerDouble :: Maybe Value -> Double
extraerDouble (Just (VDouble d)) = d
extraerDouble _                  = 0.0            -- Si es Nothing o no es número

manejar :: Op -> String -> Table -> Value
manejar op aggCol tablaGrupo = 
	let 
		valores = map (\r -> extraerDouble (Map.lookup aggCol r)) (rows tablaGrupo)
	in
		case op of 
			AVG -> 
				if null valores then VDouble 0.0 
					else VDouble (sum valores / fromIntegral (length valores))

			SUM-> 
				VDouble (sum valores)

			COUNT -> 
				VDouble (fromIntegral (length (rows tablaGrupo)))

			MAX -> 
			 if null valores then VDouble 0 else VDouble (maximum valores)

			MIN -> 
				if null valores then VDouble 0 else VDouble (minimum valores)

pasaraString :: Op -> String
pasaraString o = case o of 
                   AVG -> "AVG"
                   SUM -> "SUM"
                   MAX -> "MAX"
                   MIN -> "MIN"
                   COUNT -> "COUNT"

-- | Función única para normalizar una fila de T2 al esquema de T1
reajustarFila :: [String] -> [String] -> Row -> Row
reajustarFila colsT1 colsT2 filaT2 =
    -- Usamos zip para asegurar que el valor en la posición i de colsT2 
    -- pase a tener la clave de la posición i en colsT1
    Map.fromList $ zip colsT1 (map (filaT2 Map.!) colsT2)

-- | Aplica el reajuste a todas las filas
alinear :: Table -> Table -> [Row]
alinear t1 t2 = map (reajustarFila (columns t1) (columns t2)) (rows t2)