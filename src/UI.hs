module UI where

import Types
import Inventory (fshiProdukt, shtoProduktInteraktiv, modifikoProduktInteraktiv, kerkoOseFiltroCLI, shfaqTabele)
import Sales
import Reports
import Persistence
import System.IO (hFlush, stdout)

-------------------------------------------------------------
-- Helper per lexim int ne UI
-------------------------------------------------------------
readIntSafe :: String -> IO Int
readIntSafe label = do
    putStr label
    hFlush stdout
    s <- getLine
    case reads s of
        [(n,"")] -> return n
        _        -> do
            putStrLn "Gabim! Shkruaj numer te plote."
            readIntSafe label

-------------------------------------------------------------
-- Menu kryesore
-------------------------------------------------------------
uiLoop :: Inventari -> HistorikShitjesh -> IO ()
uiLoop inv sh = do
    putStrLn "========== FRUIT & VEGETABLE SHOP =========="
    putStrLn "1. Shfaq te gjitha produktet"
    putStrLn "2. Kerko ose filtro produktet"
    putStrLn "3. Menaxho produkte (shto/rregullo)"
    putStrLn "4. Shit produkt"
    putStrLn "5. Raporti"
    putStrLn "0. Dil"
    putStr   "Zgjidh: "
    hFlush stdout

    op <- getLine
    case op of
        "1" -> do
            shfaqTabele inv
            uiLoop inv sh

        "2" -> do
            invFiltruar <- kerkoOseFiltroCLI inv
            shfaqTabele invFiltruar
            uiLoop inv sh

        "3" -> menaxhoProdukteMenu inv sh

        "4" -> do
            putStr "Produkt: "
            hFlush stdout
            emer <- getLine
            sas  <- readIntSafe "Sasia: "
            (inv2, shNew) <- bejShitje emer sas inv
            if produktiShitur shNew == "Gabim"
               then uiLoop inv sh
               else do
                   let sh2 = sh ++ [shNew]
                   ruajInventar inv2
                   ruajShitjet sh2
                   ruajShitjeNeRaport shNew
                   uiLoop inv2 sh2

        "5" -> do
            menuRaporte inv sh

        "0" -> putStrLn "Programi u mbyll."

        _   -> do
            putStrLn "Gabim! Zgjedhje e panjohur."
            uiLoop inv sh

-------------------------------------------------------------
-- Menaxho produkte (shto / rregullo)
-------------------------------------------------------------
menaxhoProdukteMenu :: Inventari -> HistorikShitjesh -> IO ()
menaxhoProdukteMenu inv sh = do
    putStrLn "---- Menaxho produkte ----"
    putStrLn "1. Shto produkt"
    putStrLn "2. Rregullo produkt"
    putStrLn "3. Fshi produkt"
    putStrLn "0. Kthehu"
    putStr   "Zgjidh: "
    hFlush stdout
    z <- getLine
    case z of
        "1" -> do
            inv2 <- shtoProduktInteraktiv inv
            ruajInventar inv2
            uiLoop inv2 sh

        "2" -> do
            inv2 <- modifikoProduktInteraktiv inv
            ruajInventar inv2
            uiLoop inv2 sh

        "3" -> do
            putStr "Shkruaj emrin e produktit qe do fshish: "
            hFlush stdout
            emer <- getLine
            let inv2 = fshiProdukt emer inv
            putStrLn "Produkti u fshi (nese ekzistonte)."
            ruajInventar inv2
            uiLoop inv2 sh

        "0" -> uiLoop inv sh

        _   -> do
            putStrLn "Zgjedhje e pasakte."
            uiLoop inv sh

-------------------------------------------------------------
-- Menu e raporteve (ditor, per date, mujor)
-------------------------------------------------------------
menuRaporte :: Inventari -> HistorikShitjesh -> IO ()
menuRaporte inv sh = do
    putStrLn "---- Raporte ----"
    putStrLn "1. Raport ditor (total)"
    putStrLn "2. Raport per nje date"
    putStrLn "3. Raport mujor"
    putStrLn "0. Kthehu"
    putStr   "Zgjidh: "
    hFlush stdout
    zg <- getLine
    case zg of
        "1" -> do
            raportTotal inv sh
            uiLoop inv sh
        "2" -> do
            putStr "Shkruaj daten (YYYY-MM-DD): "
            hFlush stdout
            d <- getLine
            raportPerDate d sh
            uiLoop inv sh
        "3" -> do
            putStr "Shkruaj muajin (YYYY-MM): "
            hFlush stdout
            m <- getLine
            raportMujor m sh
            uiLoop inv sh
        "0" -> uiLoop inv sh
        _   -> do
            putStrLn "Zgjedhje e pasakte."
            uiLoop inv sh
