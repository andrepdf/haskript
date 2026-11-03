module Main (main) where

import Control.Monad.IO.Class
import Data.Text qualified as T
import System.Console.Haskeline

import Haskript

loop :: InputT IO ()
loop =
    getInputLine ">> " >>= \case
        Nothing    -> return ()
        Just input -> do
            let text = T.pack input
            liftIO (eval text) >>= \case
                Left err  -> outputStrLn err
                Right res -> outputStrLn $ show (res :: Int)
            loop

main :: IO ()
main = runInputT defaultSettings loop
