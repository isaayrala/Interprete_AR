module CsvToHaskell where 
import Data.List
import Lang
import Text.Read (readMaybe)
import qualified Data.Map as Map

toValueChecked :: String -> Value
toValueChecked s = case readMaybe s :: Maybe Double of
              Just n  -> VDouble n
              Nothing -> VString s

-- Verificamos si un Value coincide con el tipo del primero
matchType :: Value -> String -> Maybe Value
matchType (VDouble _) s = case readMaybe s :: Maybe Double of
                            Just n -> Just (VDouble n)
                            Nothing -> Nothing -- Error: se esperaba un Double
matchType (VString _) s = Just (VString s)     -- Un String acepta cualquier cosa

splitByComma :: String -> [String]
splitByComma [] = []
splitByComma s =
  let (campo, resto) = break (== ',') s
  in campo : case resto of
               []     -> []
               (_:xs) -> splitByComma xs

zipear :: [String] -> [Value] -> Map.Map String Value
zipear columnas valores = Map.fromList (zip columnas valores)

convert :: String -> String -> IO Table
convert path n = do
  content <- readFile path
  let filas = lines content
  let tablaRaw = map splitByComma filas
  
  if null tablaRaw || length tablaRaw < 2
    then error "El archivo debe tener al menos una fila de encabezado y una de datos para inferir tipos"
    else do
      let columnas = head tablaRaw
      let datosRaw = tail tablaRaw
      
      -- Inferimos los tipos de la PRIMERA fila de datos
      let primeraFilaRaw = head datosRaw
      let moldes = map toValueChecked primeraFilaRaw -- obtenemos una lista de values
      
      let checkFila :: [String] -> Maybe [Value]
          checkFila strings = sequence (zipWith matchType moldes strings)
          -- sequence convierte [Maybe Value] en Maybe [Value]. Si hay un solo Nothing, todo es Nothing.
          -- se usa zipWith porque tenemos que matchear: el tipo del primer valor de una fila cualquiera con el primero de 
          -- "moldes", el 2do con el 2do, etc.

      -- obligamos a todas las filas que tengan el mismo tipo que la primera 
      -- obtenemos una fila de Value encapsulada en Maybe
      case mapM checkFila datosRaw of
        Nothing -> error "Error de tipo: Una celda no coincide con el tipo de la primera fila de su columna."
        Just filasValues -> 
          return $ Table
                    { name    = n,
                      columns = columnas,
                      rows    = map (zipear columnas) filasValues -- creamos el Map String Value 
                    }

