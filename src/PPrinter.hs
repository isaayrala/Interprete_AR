module PPrinter where
import Prettyprinter
import Prettyprinter.Render.Text (putDoc)
import Lang
import Data.Map as Map
import Prettyprinter.Render.Text (renderStrict)
import Data.Text (unpack)

-- Pasamos de Value a Doc
prettyValue :: Maybe Value -> Doc ann
prettyValue Nothing          = pretty "NULL"       -- Qué mostrar si no hay nada
prettyValue (Just (VString texto)) = pretty (show texto) -- Si es string
prettyValue (Just (VDouble d)) = pretty d

-- Pasamos cada String de mis atributos a Doc y obtenemos una lista 
ppcolumns :: Table -> [Doc ann]
ppcolumns t = Prelude.map (\s -> fill 15 (pretty s)) (columns t)

-- Pasamos cada fila a Doc y obtenemos una lista
pprows :: Table ->[Doc ann]
pprows t =   (Prelude.map (\r -> hsep (Prelude.map (\c -> fill 15 (prettyValue (Map.lookup c r)))(columns t))) (rows t))
-- las filas de una tabla son una lista de MAPAS 
-- estos mapas estan formados por String Value 

-- Hacemos el trabajo de pasar las columnas a Doc 
-- y también las filas a Doc de una tabla
-- hsep y vsep sirven para acomodar 
tableToDoc :: Table -> Doc ann
tableToDoc t = 
  let r1 = ppcolumns t    
      r2 = pprows t

  in vsep [ hsep r1   -- El encabezado horizontal
          , vsep r2   -- Las filas ya apiladas
          ]


-- Pasamos un Doc a String
-- defaultLayoutOptions: define ancho max de linea y comportamiento de ajuste, en este caso se establecen las Default
-- devuelve un documento de tipo SimpleDocStream
-- renderStrict: pasa el documento "acomodado" que nos dio defaultLayoutOptions a Text
-- unpack pasa de Text a String
renderTable :: Doc ann -> String
renderTable = unpack
            . renderStrict
            . layoutSmart defaultLayoutOptions
