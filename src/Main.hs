module Main where

import Types
import Persistence
import UI

main :: IO ()
main = do
    putStrLn "Po ngarkohet inventari..."
    inv <- lexoInventar
    putStrLn "Po ngarkohen shitjet..."
    sh  <- lexoShitjet
    uiLoop inv sh
