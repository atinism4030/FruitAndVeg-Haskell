module Sales where

import Types
import Product
import Inventory (updateProdukt)
import System.IO (hFlush, stdout)
import Data.Time (getCurrentTime, utctDay)   -- SHTUAR

-------------------------------------------------------------
gjejProduktPerShitje :: String -> Inventari -> IO (Maybe Produkt)
gjejProduktPerShitje emer inv =
    case gjejProdukt emer inv of
        Just p  -> return (Just p)
        Nothing -> do
            putStrLn "Produkti nuk u gjet ne inventar."
            return Nothing

-------------------------------------------------------------
verifikoStokun :: Produkt -> Int -> IO Bool
verifikoStokun p sas
    | sas <= 0 = do
        putStrLn "Sasia duhet te jete me e madhe se 0."
        return False
    | sas > sasia p = do
        putStrLn "Nuk ka stok te mjaftueshem."
        return False
    | otherwise = return True

-------------------------------------------------------------
-- Marrja automatike e dates nga kompjuteri
-------------------------------------------------------------
merrDateNgaUser :: IO String
merrDateNgaUser = do
    now <- getCurrentTime
    return (show (utctDay now))  -- Formats: YYYY-MM-DD

-------------------------------------------------------------
bejShitje :: String -> Int -> Inventari -> IO (Inventari, Shitje)
bejShitje emer sas inv = do
    mp <- gjejProduktPerShitje emer inv
    case mp of
        Nothing -> do
            putStrLn "Shitja deshtoi (produkt i panjohur)."
            return (inv, Shitje "Gabim" 0 0 0 "0000-00-00")

        Just p -> do
            ok <- verifikoStokun p sas
            if not ok
               then do
                   putStrLn "Shitja deshtoi (stok ose sasi gabim)."
                   return (inv, Shitje "Gabim" 0 0 0 "0000-00-00")
               else do
                   dataS <- merrDateNgaUser
                   let tot  = fromIntegral sas * cmimi p
                       sh   = Shitje (emri p) sas (cmimi p) tot dataS
                       inv2 = updateProdukt emer
                                (\pr -> pr { sasia = sasia pr - sas }) inv

                   putStrLn "Shitja u krye me sukses."
                   return (inv2, sh)
