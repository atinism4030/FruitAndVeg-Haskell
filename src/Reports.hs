module Reports where

import Types

-------------------------------------------------------------
llojeFruta :: Inventari -> Int
llojeFruta inv = length [p | p <- inv, kategoria p == Frut]

llojePerime :: Inventari -> Int
llojePerime inv = length [p | p <- inv, kategoria p == Perime]

sasiFruta :: Inventari -> Int
sasiFruta inv = sum [sasia p | p <- inv, kategoria p == Frut]

sasiPerime :: Inventari -> Int
sasiPerime inv = sum [sasia p | p <- inv, kategoria p == Perime]

showMKD :: Double -> String
showMKD x = show x ++ " MKD"

totalSasia :: Inventari -> Int
totalSasia inv = sum (map sasia inv)

llojeProduktesh :: Inventari -> Int
llojeProduktesh inv = length inv

vleraInventarit :: Inventari -> Double
vleraInventarit inv = sum [cmimi p * fromIntegral (sasia p) | p <- inv]

totalFitime :: HistorikShitjesh -> Double
totalFitime sh = sum (map totali sh)

-------------------------------------------------------------
raportTotal :: Inventari -> HistorikShitjesh -> IO ()
raportTotal inv sh = do
    putStrLn ""
    putStrLn "=================== RAPORTI DITOR ==================="
    putStrLn ("Lloje produktesh total        : " ++ show (llojeProduktesh inv))
    putStrLn (" - Lloje Fruta                : " ++ show (llojeFruta inv))
    putStrLn (" - Lloje Perime               : " ++ show (llojePerime inv))
    putStrLn "------------------------------------------------------"
    putStrLn ("Sasia totale ne stok          : " ++ show (totalSasia inv))
    putStrLn (" - Sasia Fruta                : " ++ show (sasiFruta inv))
    putStrLn (" - Sasia Perime               : " ++ show (sasiPerime inv))
    putStrLn "------------------------------------------------------"
    putStrLn ("Vlera totale e inventarit     : " ++ showMKD (vleraInventarit inv))
    putStrLn ("Fitimet totale nga shitjet    : " ++ showMKD (totalFitime sh))
    putStrLn ("Numri total i shitjeve        : " ++ show (length sh))
    putStrLn "======================================================"
    putStrLn ""

-------------------------------------------------------------
raportPerDate :: String -> HistorikShitjesh -> IO ()
raportPerDate date sh = do
    let filt = [x | x <- sh, dataShitjes x == date]
    putStrLn ""
    putStrLn ("==== RAPORT PER DATE: " ++ date ++ " ====")
    if null filt
        then putStrLn "Nuk ka shitje per kete date.\n"
        else do
            putStrLn ("Numri i shitjeve: " ++ show (length filt))
            putStrLn ("Fitimi total   : " ++ showMKD (sum (map totali filt)))
            putStrLn ""

-------------------------------------------------------------
raportMujor :: String -> HistorikShitjesh -> IO ()
raportMujor pref sh = do
    let filt = [x | x <- sh, take 7 (dataShitjes x) == pref]
    putStrLn ""
    putStrLn ("==== RAPORT MUJOR: " ++ pref ++ " ====")
    if null filt
        then putStrLn "Nuk ka shitje per kete muaj.\n"
        else do
            putStrLn ("Numri i shitjeve: " ++ show (length filt))
            putStrLn ("Fitimi total   : " ++ showMKD (sum (map totali filt)))
            putStrLn ""
