module Main (main) where

import Control.Monad.IO.Class
import Data.Text (Text)
import Debug.RecoverRTTI
import System.Console.Haskeline

import Data.Text qualified as T

import Haskript

loop :: Text -> InputT IO ()
loop acc =
    let prompt = if T.null acc then ">> " else ".. "
     in getInputLine prompt >>= \case
        Nothing    -> pure ()
        Just input -> do
            let line = T.pack input
            if T.null (T.strip line)
                then do
                    let script = T.stripEnd acc
                    if T.null script
                        then pure ()
                        else do
                            liftIO (eval script) >>= \case
                                Left err  -> outputStrLn err
                                Right res -> outputStrLn (anythingToString res)
                    loop T.empty
                else loop (acc <> line)

main :: IO ()
main = runInputT defaultSettings (loop T.empty)
