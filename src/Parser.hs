module Parser (AST, parse) where

import Control.Monad.Except
import Data.Tree

import Lexer

type AST = Tree Token

-- returns list of arguments and remaining tokens
argList :: [Token] -> Except String ([AST], [Token])
argList tokens =
    case tokens of
        (CommaToken : rest) -> do
            (arg, remain) <- expr rest
            (args, afterArgs) <- argList remain
            return (arg : args, afterArgs)
        _ -> return ([], tokens)

factor :: [Token] -> Except String (AST, [Token])
factor (IdToken i : LParenToken : rest) = do
    (arg, remain) <- expr rest
    (args, remain2) <- argList remain
    case remain2 of
        (RParenToken : evenMore) -> return (Node (IdToken i) (arg : args), evenMore)
        _ -> throwError "Expected: )"
factor (IdToken i : rest) = return (Node (IdToken i) [], rest)
factor (FloatToken f : rest) = return (Node (FloatToken f) [], rest)
factor (SubToken : tokens) = do
    (tree, rest) <- factor tokens
    return (Node SubToken [tree], rest)
factor (LParenToken : tokens) = do
    (tree, rest) <- expr tokens
    case rest of
        (RParenToken : remain) -> return (tree, remain)
        (token : _) -> throwError $ "Expected: )\nActual: " ++ show token
        [] -> throwError "Unexpected end of file"
factor [] = throwError "Unexpected end of file"
factor tokens = throwError $ "Failed to parse: " ++ concatMap show tokens

chainLeft ::
    ([Token] -> Except String (AST, [Token])) -> -- next precedence level
    [Token] -> -- operators at this level of precedence
    [Token] -> -- input tokens
    Except String (AST, [Token]) -- parsed output
chainLeft nextPrec ops input = uncurry chainLeft' =<< nextPrec input
  where
    chainLeft' :: AST -> [Token] -> Except String (AST, [Token])
    chainLeft' left [] = return (left, [])
    chainLeft' left (op : tokens)
        | op `notElem` ops = return (left, op : tokens)
        | otherwise = do
            (right, rest) <- nextPrec tokens
            chainLeft' (Node op [left, right]) rest

term :: [Token] -> Except String (AST, [Token])
term = chainLeft factor [MulToken, DivToken]

expr :: [Token] -> Except String (AST, [Token])
expr (IdToken i : AssignToken : tokens) = do
    (tree, rest) <- expr tokens
    return (Node AssignToken [Node (IdToken i) [], tree], rest)
expr tokens = chainLeft term [AddToken, SubToken] tokens

funcDecl :: [Token] -> Maybe (Except String (AST, [Token]))
funcDecl (IdToken f : LParenToken : arg : tokens) = do
    case runExcept (argList tokens) of
        Left e -> Just $ throwError e
        Right (args, rest) -> case rest of
            (RParenToken : AssignToken : remain) -> Just $ do
                (right, afterExpr) <- expr remain
                return (Node AssignToken [Node (IdToken f) (Node arg [] : args), right], afterExpr)
            _ -> Nothing
funcDecl _ = Just $ throwError "Not a function declaration"

checkParse :: AST -> [Token] -> Except String AST
checkParse ast [] = return ast
checkParse _ tokens = throwError $ "Failed to parse: " ++ concatMap show tokens

parse :: [Token] -> Except String AST
parse [UnbindToken, IdToken i] = return $ Node UnbindToken [Node (IdToken i) []]
parse (UnbindToken : IdToken f : LParenToken : arg : tokens) = do
    (args, rest) <- argList tokens
    case rest of
        [RParenToken] -> return $ Node UnbindToken [Node (IdToken f) (Node arg [] : args)]
        _ -> throwError "Expected: )"
parse (UnbindToken : tokens) = throwError $ "Expected: identifier\nActual: " ++ concatMap show tokens
parse tokens@(IdToken _ : LParenToken : _) =
    case funcDecl tokens of
        -- this was a function declaration
        Just func -> case runExcept func of
            Left e -> throwError e
            Right (tree, rest) -> checkParse tree rest
        -- this was not a function declaration
        Nothing -> uncurry checkParse =<< expr tokens
parse tokens = uncurry checkParse =<< expr tokens
