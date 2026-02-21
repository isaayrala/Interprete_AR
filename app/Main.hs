module Main where
import Lang
import Parser
import Eval 
import qualified Data.Map as Map
import CsvToHaskell
import MonadM
import System.Console.Haskeline
import Control.Monad.IO.Class (liftIO)
import PPrinter
-- Función auxiliar para pedir tabla
pedirTabla :: String -> EvalAR Table
pedirTabla nombre = EvalAR $ \env -> Map.lookup nombre env

main :: IO ()
main = do
    putStrLn "Bienvenido al Intérprete SQL (Para ayuda ingrese H)"
    -- Iniciamos el bucle con un contexto vacío
    -- esto habria que cambiarlo, el contexto tiene que arrancar con las tablas S,P,J 
    -- y habria que llamar a convert (archivo)
    tablaS <- (convert "tables/S.csv" "S")
    tablaP <- (convert "tables/P.csv" "P")
    tablaJ <- (convert "tables/J.csv" "J")
    let m0 = (Map.insert "S" tablaS Map.empty) 
    let m1 = (Map.insert "P" tablaP m0) 
    let m2 = (Map.insert "J" tablaJ m1) 
    buclePrincipal m2


buclePrincipal :: Env -> IO ()
buclePrincipal env = runInputT defaultSettings (loop env)
  where
    loop :: Env -> InputT IO ()
    loop actualEnv = do
        minput <- getInputLine "AR> "
        case minput of
            Nothing -> return () -- Salida con Ctrl+D            
            -- Opción de Ayuda
            Just "H" -> do
                mostrarHelp
                loop actualEnv
            Just "HELP" -> do
                mostrarHelp
                loop actualEnv

            Just "CARGAR" -> do
                nombre <- waitResponse "Nombre de la tabla\n"
                path <- waitResponse "Ingrese path:\n"
                -- Usamos liftIO para manejar posibles errores de lectura
                tabla <- liftIO $ convert path nombre
                liftIO $ putStrLn $ "Tabla " ++ nombre ++ " cargada con éxito."
                loop (Map.insert nombre tabla actualEnv)


            Just input -> do
                let rel = case runRel input of
                                Right r -> r 
                                Left _  -> T "Error" 
                
                case runEval (eval rel) actualEnv of
                    Just tablaRes -> do
                        liftIO $ putStrLn $ renderTable (tableToDoc tablaRes)
                        loop actualEnv
                    Nothing -> do
                        liftIO $ putStrLn "Error en la consulta"
                        loop actualEnv

-- Función para imprimir el manual de usuario
mostrarHelp :: InputT IO ()
mostrarHelp = liftIO $ do
    putStrLn "\n-----------------------------------------------------------"
    putStrLn "          AYUDA PARA EL INTERPRETE DE AR"
    putStrLn "-----------------------------------------------------------"
    putStrLn " H o HELP  : Muestra este mensaje de ayuda."
    putStrLn " CARGAR    : Carga una tabla desde un archivo CSV."
    putStrLn "             (Pide nombre de tabla y path del archivo)."
    putStrLn " Ctrl+D    : Finaliza la ejecución del intérprete."
    putStrLn " <Consulta>: Ingrese una expresión de Álgebra Relacional."
    putStrLn " CONSUL    : Ayuda para hacer consultas       "
    putStrLn "-----------------------------------------------------------\n"

mostrarSintax :: InputT IO ()
mostrarSintax = liftIO $ do
    putStrLn "\n-----------------------------------------------------------"
    putStrLn "          AYUDA PARA HACER CONSULTAS"
    putStrLn "-----------------------------------------------------------"
    putStrLn " Para una tabla: (T NombreTabla)  "
    putStrLn " Para selección: SELECT (Edad = 10) (otra consulta o tabla)  "
    putStrLn " Para proyección: PROYECT (Atributo1,...,Atributon) (una consulta o tabla)"
    putStrLn " Para op binarias: UNION/DIF/INTERSEC/PROD/DIV/NATPROD (consulta o tabla) (consulta o tabla)  "
    putStrLn " Para renombre: RENAME NamedeRenombre (consulta o tabla) "
    putStrLn " Para agrupar: AGRUP Atributo1 AVG/MAX/MIN/COUNT/SUM Atributo2 (consulta o tabla)  "
    putStrLn "-----------------------------------------------------------\n"


waitResponse :: String -> InputT IO String
waitResponse s = do 
    response <- getInputLine s
    case response of 
        Just x -> return x
        Nothing -> waitResponse s

    
