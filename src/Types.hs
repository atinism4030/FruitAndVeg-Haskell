module Types where

-- Kategorite
data Kategoria
    = Frut
    | Perime
    deriving (Show, Read, Eq)

-- Produkti
data Produkt = Produkt
    { emri      :: String
    , kategoria :: Kategoria
    , cmimi     :: Double
    , sasia     :: Int
    }
    deriving (Show, Read, Eq)

-- Shitja
data Shitje = Shitje
    { produktiShitur :: String
    , sasiaShitur    :: Int
    , cmimiNjesi     :: Double
    , totali         :: Double
    , dataShitjes    :: String  -- YYYY-MM-DD
    }
    deriving (Show, Read, Eq)

type Inventari = [Produkt]
type HistorikShitjesh = [Shitje]

data Filtrim
    = VetemFruta
    | VetemPerime
    | TeGjitha
    deriving (Show, Read, Eq)
