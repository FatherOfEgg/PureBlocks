module Main (main) where

import qualified MyLib (mainGame)

main :: IO ()
main = do
    putStrLn "Hello, Haskell!"
    MyLib.mainGame
