module Persistence where

import Types
import System.IO
import System.Directory (doesFileExist, removeFile, renameFile, createDirectoryIfMissing)
import Control.Exception (catch, IOException)
import Control.Monad (when)

-------------------------------------------------------------
-- Lexim i sigurt
-------------------------------------------------------------
safeReadFile :: FilePath -> IO String
safeReadFile path = catch (readFile path) handler
  where
    handler :: IOException -> IO String
    handler _ = return ""

-------------------------------------------------------------
-- Shkrim me file te perkohshem + renameFile (safe per Windows)
-------------------------------------------------------------
safeWrite :: FilePath -> String -> IO ()
safeWrite path content = do
    let temp = path ++ ".tmp"
    writeFile temp content
    exists <- doesFileExist path
    when exists (removeFile path)
    renameFile temp path

-------------------------------------------------------------
-- Ruaj inventarin
-------------------------------------------------------------
ruajInventar :: Inventari -> IO ()
ruajInventar inv = do
    let content = unlines (map show inv)
    safeWrite "inventari.txt" content

-------------------------------------------------------------
-- Lexo inventarin
-------------------------------------------------------------
lexoInventar :: IO Inventari
lexoInventar = do
    txt <- safeReadFile "inventari.txt"
    return (map parseProdukt (lines txt))

parseProdukt :: String -> Produkt
parseProdukt s =
    case reads s of
        [(p,"")] -> p
        _        -> Produkt "Gabim" Frut 0 0

-------------------------------------------------------------
-- Ruaj shitjet (file kryesor)
-------------------------------------------------------------
ruajShitjet :: HistorikShitjesh -> IO ()
ruajShitjet sh = do
    let content = unlines (map show sh)
    safeWrite "shitje_data.txt" content

-------------------------------------------------------------
-- Lexo shitjet
-------------------------------------------------------------
lexoShitjet :: IO HistorikShitjesh
lexoShitjet = do
    txt <- safeReadFile "shitje_data.txt"
    return (map parseShitje (lines txt))

parseShitje :: String -> Shitje
parseShitje s =
    case reads s of
        [(x,"")] -> x
        _        -> Shitje "Gabim" 0 0 0 "0000-00-00"

-------------------------------------------------------------
-- Ruaj nje shitje ne folder special:
-- raports/<MM-YYYY>/sh_DD_MM_YYYY.txt
-------------------------------------------------------------
ruajShitjeNeRaport :: Shitje -> IO ()
ruajShitjeNeRaport sh =
    case splitDate (dataShitjes sh) of
        Just (yyyy, mm, dd) -> do
            let monthFolder = "raports/" ++ mm ++ "-" ++ yyyy
            createDirectoryIfMissing True monthFolder
            let fileName = monthFolder ++ "/sh_" ++ dd ++ "_" ++ mm ++ "_" ++ yyyy ++ ".txt"
            appendFile fileName (show sh ++ "\n")
        Nothing -> return ()

-------------------------------------------------------------
-- Helper per ndarjen e dates YYYY-MM-DD
-------------------------------------------------------------
splitDate :: String -> Maybe (String, String, String)
splitDate s =
    case wordsWhen (== '-') s of
        [yyyy, mm, dd] -> Just (yyyy, mm, dd)
        _              -> Nothing

wordsWhen :: (Char -> Bool) -> String -> [String]
wordsWhen p str =
    case dropWhile p str of
        "" -> []
        s' -> w : wordsWhen p s''
              where (w, s'') = break p s'
