module Lang where
import qualified Data.Map as M

-------------------------------------------------------------------------------
-- * Condiciones para el Select 
-------------------------------------------------------------------------------
data Cond
  = Eq Value Value
  | InEq Value Value
  | Geq Value Value
  | Leq Value Value 
  | Gt Value Value 
  | Lt Value Value 
  | And Cond Cond
  | Or Cond Cond
  deriving Show

-------------------------------------------------------------------------------
-- * Value necesario para poder permitir polimorfismo
-------------------------------------------------------------------------------
data Value
  = VDouble Double
  | VString String
  | VCol String
  deriving (Show, Ord, Eq)

-------------------------------------------------------------------------------
-- * Tipos necesarios para definir y/o entender las Rel
-------------------------------------------------------------------------------
-- En Lang.hs
data Op = AVG | SUM | COUNT | MAX | MIN 
  deriving (Show, Eq)
type Atributo = String

-------------------------------------------------------------------------------
-- * Lenguaje del sistema (Consultas)
-------------------------------------------------------------------------------
-- tienen el nombre de Rel porque sabemos que todas las expresiones del AR, son RELACIONES
data Rel 
  = T String 
  | Select Cond Rel 
  | Proyect [Atributo] Rel 
  | Union Rel Rel 
  | Dif Rel Rel 
  | Prod Rel Rel 
  | Rename String Rel  
  | Intersec Rel Rel 
  | NatProd Rel Rel 
  | Agrup Atributo Op Atributo Rel 
  | Div Rel Rel 
  deriving Show

-------------------------------------------------------------------------------
-- * Cómo está formada una Table (filas y columnas)
-------------------------------------------------------------------------------
type Row = M.Map String Value

data Table = Table
  { name :: String,
    columns :: [String]
  , rows    :: [Row]
  } deriving Show

emptyTable = Table
  { name = "",
    columns = [],
    rows = []
}

-------------------------------------------------------------------------------
-- * Tipo que nos servirá para el manejo de la mónada
-------------------------------------------------------------------------------
type Env = M.Map String Table