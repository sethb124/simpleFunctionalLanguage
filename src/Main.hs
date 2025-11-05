module Main (main) where

import Control.Monad.State (runState)
import Control.Monad.Trans.Except (runExceptT)
import Data.Map (empty)

import Control.Monad ((<=<))
import Control.Monad.Except (runExcept)
import Interpreter
import Lexer
import Parser

printError :: String -> IO ()
printError e = putStr $ "Error:\n" ++ unlines (map ("    " ++) $ lines e)

main :: IO ()
main = loop empty
  where
    loop :: SymTable -> IO ()
    loop st = do
        input <- getLine
        case runExcept $ parse <=< tokenize $ input of
            Left e -> do
                printError e
                loop st
            Right ast -> do
                let (result, newST) = runState (runExceptT (eval ast)) st
                -- print tokens
                -- putStr $ drawTree $ fmap show ast
                case result of
                    Left e -> printError e
                    Right (FloatVal f)
                        | f < 1000 && f == fromIntegral (round f :: Integer) -> print (round f :: Integer)
                        | otherwise -> print f
                    _ -> return ()
                loop newST
