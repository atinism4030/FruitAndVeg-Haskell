module Inventory where

import Types
import Product
import System.IO (hFlush, stdout)

-------------------------------------------------------------
-- Helper per lexim te sigurt numerash
-------------------------------------------------------------
askInt :: String -> IO Int
askInt msg = do
    putStr msg
    hFlush stdout
    s <- getLine
    case reads s of
        [(n,"")] -> return n
        _        -> do
            putStrLn "Gabim! Shkruaj numer te plote."
            askInt msg

askDouble :: String -> IO Double
askDouble msg = do
    putStr msg
    hFlush stdout
    s <- getLine
    case reads s of
        [(n,"")] -> return n
        _        -> do
            putStrLn "Gabim! Shkruaj numer (p.sh. 120.5)."
            askDouble msg

askLinePrompt :: String -> IO String
askLinePrompt msg = do
    putStr msg
    hFlush stdout
    getLine

-------------------------------------------------------------
shfaqTabele :: Inventari -> IO ()
shfaqTabele [] = putStrLn "Nuk ka produkte ne inventar."
shfaqTabele inv = do
    putStrLn "-----------------------------------------------------------"
    putStrLn "| Emri           | Kategoria | Cmimi      | Sasia |"
    putStrLn "-----------------------------------------------------------"
    mapM_ (putStrLn . formatoProdukt) inv
    putStrLn "-----------------------------------------------------------"

-------------------------------------------------------------
kerkoOseFiltroCLI :: Inventari -> IO Inventari
kerkoOseFiltroCLI inv = do
    putStrLn "Zgjidh menyren e kerkim/filtrimit:"
    putStrLn "1. Kerko produkt sipas emrit"
    putStrLn "2. Vetem fruta"
    putStrLn "3. Vetem perime"
    putStrLn "4. Te gjitha produktet"
    putStr   "Zgjedhja: "
    hFlush stdout
    zg <- getLine

    case zg of
        "1" -> do
            emer <- askLinePrompt "Shkruaj emrin: "
            case gjejProdukt emer inv of
                Nothing -> do
                    putStrLn "Produkti nuk u gjet."
                    return []
                Just p  -> do
                    putStrLn (formatoProdukt p)
                    return [p]
        "2" -> return (filtroProdukte VetemFruta inv)
        "3" -> return (filtroProdukte VetemPerime inv)
        "4" -> return inv
        _   -> do
            putStrLn "Zgjedhje e pasakte."
            return inv

-------------------------------------------------------------
shtoProduktInteraktiv :: Inventari -> IO Inventari
shtoProduktInteraktiv inv = do
    emer <- askLinePrompt "Emri: "

    kStr <- askLinePrompt "Kategoria (Frut/Perime): "
    let kat =
            case kStr of
                "Perime" -> Perime
                "perime" -> Perime
                _        -> Frut

    cm  <- askDouble "Cmimi (MKD): "
    sa  <- askInt "Sasia: "

    let prod = Produkt emer kat cm sa
    putStrLn "Produkti u shtua."
    return (shtoProdukt prod inv)

-------------------------------------------------------------
modifikoProduktInteraktiv :: Inventari -> IO Inventari
modifikoProduktInteraktiv inv = do
    emer <- askLinePrompt "Shkruaj emrin e produktit: "

    case gjejProdukt emer inv of
        Nothing -> do
            putStrLn "Produkti nuk ekziston."
            return inv
        Just p  -> do
            putStrLn "Produkt i gjetur:"
            putStrLn (formatoProdukt p)
            putStrLn "1. Ndrysho emrin"
            putStrLn "2. Ndrysho kategorine"
            putStrLn "3. Ndrysho cmimin"
            putStrLn "4. Shto sasi"
            putStrLn "5. Largo sasi"
            putStr   "Zgjedhja: "
            hFlush stdout
            z <- getLine
            case z of
                "1" -> do
                    eRe <- askLinePrompt "Emri i ri: "
                    return (updateProdukt emer (\pr -> pr { emri = eRe }) inv)

                "2" -> do
                    kRe <- askLinePrompt "Frut/Perime: "
                    let kk =
                            case kRe of
                                "Perime" -> Perime
                                "perime" -> Perime
                                _        -> Frut
                    return (updateProdukt emer (\pr -> pr { kategoria = kk }) inv)

                "3" -> do
                    c <- askDouble "Cmimi i ri: "
                    return (updateProdukt emer (\pr -> pr { cmimi = c }) inv)

                "4" -> do
                    s <- askInt "Sasia per shtim: "
                    return (updateProdukt emer
                        (\pr -> pr { sasia = sasia pr + s }) inv)

                "5" -> do
                    s <- askInt "Sasia per largim: "
                    return (updateProdukt emer
                        (\pr -> pr { sasia = max 0 (sasia pr - s) }) inv)

                _ -> do
                    putStrLn "Zgjedhje e pasakte."
                    return inv

-------------------------------------------------------------
-- KETE LOGJIKE E LEME SI ESHTE (updateProdukt)
-------------------------------------------------------------
updateProdukt :: String -> (Produkt -> Produkt) -> Inventari -> Inventari
updateProdukt _ _ [] = []
updateProdukt emer f (p:ps)
    | map toLower (emri p) == map toLower emer = f p : ps
    | otherwise = p : updateProdukt emer f ps
  where
    toLower c =
        if c >= 'A' && c <= 'Z'
           then toEnum (fromEnum c + 32)
           else c

-------------------------------------------------------------
-- Fshirja e produktit nga inventari
-------------------------------------------------------------
fshiProdukt :: String -> Inventari -> Inventari
fshiProdukt emer inv =
    [p | p <- inv, map toLow (emri p) /= map toLow emer]
  where
    toLow c =
        if c >= 'A' && c <= 'Z'
           then toEnum (fromEnum c + 32)
           else c