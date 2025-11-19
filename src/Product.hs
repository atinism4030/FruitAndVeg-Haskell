module Product where

import Types

-------------------------------------------------------------
-- Krahasim i emrit pa sensitives (case-insensitive)
-------------------------------------------------------------
eqEmri :: String -> Produkt -> Bool
eqEmri emer p = map low (emri p) == map low emer
  where
    low c =
        if c >= 'A' && c <= 'Z'
           then toEnum (fromEnum c + 32)
           else c

-------------------------------------------------------------
gjejProdukt :: String -> Inventari -> Maybe Produkt
gjejProdukt _ [] = Nothing
gjejProdukt emer (p:ps)
    | eqEmri emer p = Just p
    | otherwise     = gjejProdukt emer ps

-------------------------------------------------------------
shtoProdukt :: Produkt -> Inventari -> Inventari
shtoProdukt p [] = [p]
shtoProdukt p (x:xs)
    | emri p == emri x =
        let sasiRe = sasia x + sasia p
        in x { sasia = sasiRe } : xs
    | otherwise = x : shtoProdukt p xs

-------------------------------------------------------------
filtroProdukte :: Filtrim -> Inventari -> Inventari
filtroProdukte TeGjitha inv    = inv
filtroProdukte VetemFruta inv  = [p | p <- inv, kategoria p == Frut]
filtroProdukte VetemPerime inv = [p | p <- inv, kategoria p == Perime]

-------------------------------------------------------------
formatoProdukt :: Produkt -> String
formatoProdukt p =
    let e = pad 15 (emri p)
        k = pad 10 (show (kategoria p))
        c = pad 10 (show (cmimi p))
        s = pad 6  (show (sasia p))
    in "| " ++ e ++ " | " ++ k ++ " | " ++ c ++ " | " ++ s ++ " |"

pad :: Int -> String -> String
pad n str = take n (str ++ repeat ' ')
