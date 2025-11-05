module Lexer (Token (..), tokenize) where

import Control.Applicative (liftA2)
import Control.Monad.Except (Except, throwError)
import Data.Char

data Token
    = FloatToken Float
    | IdToken String
    | AddToken
    | SubToken
    | MulToken
    | DivToken
    | AssignToken
    | LParenToken
    | RParenToken
    | CommaToken
    | UnbindToken
    deriving (Eq)

instance Show Token where
    show (FloatToken f) = show f
    show (IdToken i) = i
    show AddToken = "+"
    show SubToken = "-"
    show MulToken = "*"
    show DivToken = "/"
    show AssignToken = "="
    show LParenToken = "("
    show RParenToken = ")"
    show CommaToken = ","
    show UnbindToken = "unbind"

tokenize :: String -> Except String [Token]
tokenize "" = return []
tokenize s@(c : cs)
    | isSpace c = tokenize $ dropWhile isSpace cs
    | c == '+' = (AddToken :) <$> tokenize cs
    | c == '-' = (SubToken :) <$> tokenize cs
    | c == '*' = (MulToken :) <$> tokenize cs
    | c == '/' = (DivToken :) <$> tokenize cs
    | c == '=' = (AssignToken :) <$> tokenize cs
    | c == '(' = (LParenToken :) <$> tokenize cs
    | c == ')' = (RParenToken :) <$> tokenize cs
    | c == ',' = (CommaToken :) <$> tokenize cs
    | isNum c =
        let (prefix, rest) = span isNum cs
         in (FloatToken (read $ c : prefix) :) <$> tokenize rest
    | isAlpha c || c == '_' =
        let (prefix, rest) = span (liftA2 (||) isAlphaNum (== '_')) s
         in case prefix of
                "unbind" -> (UnbindToken :) <$> tokenize rest
                _ -> (IdToken prefix :) <$> tokenize rest
    | otherwise = throwError $ "Unexpected input: " ++ [c]
  where
    isNum = liftA2 (||) isDigit (== '.')
