{-# LANGUAGE LambdaCase #-}

module Interpreter (SymTable, Val (..), eval) where

import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.State (MonadState (get, put), State, evalState, modify)
import Data.Map (Map, delete, fromList, insert, lookup, union)
import Data.Maybe (mapMaybe)
import Data.Tree
import Prelude hiding (lookup)

import Lexer
import Parser

type SymTable = Map String Val
type Env = ExceptT String (State SymTable) Val
type Arity = Int

data Val
    = FloatVal Float
    | FuncVal Arity [([Token], [Val] -> Env)]
    | None

match :: Val -> Token -> Bool
match val token = case (val, token) of
    (FloatVal x, FloatToken y) -> x == y
    (_, IdToken _) -> True
    _ -> False

patternMatch :: [Val] -> [([Token], [Val] -> Env)] -> Maybe ([Val] -> Env)
patternMatch _ [] = Nothing
patternMatch args ((pattern, fn) : patterns) =
    if all (uncurry match) (zip args pattern)
        then Just fn
        else patternMatch args patterns

evalBin :: (Float -> Float -> Float) -> AST -> AST -> Env
evalBin f l r = do
    lv <- eval l
    rv <- eval r
    case (lv, rv) of
        (FloatVal x, FloatVal y) -> return $ FloatVal $ f x y
        _ -> throwError "Type error"

eval :: AST -> Env
eval (Node AddToken [l, r]) = evalBin (+) l r
eval (Node SubToken [l, r]) = evalBin (-) l r
eval (Node MulToken [l, r]) = evalBin (*) l r
eval (Node DivToken [l, r]) = evalBin (/) l r
eval (Node SubToken [t]) = do
    tv <- eval t
    case tv of
        (FloatVal x) -> return $ FloatVal (-x)
        _ -> throwError "Type error"
eval (Node (FloatToken f) []) = return $ FloatVal f
-- unbinding a variable
eval (Node UnbindToken [Node (IdToken i) []]) = do
    modify $ delete i
    return None
-- unbinding a pattern
eval (Node UnbindToken [Node (IdToken i) args]) = do
    st <- get
    let argVals =
            map
                ( \case
                    (Node (IdToken t) []) -> IdToken t
                    (Node (FloatToken t) []) -> FloatToken t
                    _ -> error "Invalid pattern"
                )
                args
    let numArgs = length args
    case lookup i st of
        Just (FuncVal arity fv)
            | numArgs /= arity -> throwError $ "Expected: " ++ show arity ++ " arguments in " ++ i ++ "\nActual: " ++ show numArgs
            | otherwise -> do
                modify $ insert i $ FuncVal arity $ case break (\(k, _) -> all (uncurry (==)) $ zip argVals k) fv of
                    (before, _ : after) -> before ++ after
                    _ -> fv
                return None
        Nothing -> throwError $ "Undeclared identifier: " ++ i
        Just (FloatVal f) -> throwError $ "Tried to apply arguments to " ++ show f
        _ -> throwError $ "Tried to apply arguments to " ++ i

-- retrieving a primitive type (or function with no args passed)
eval (Node (IdToken i) []) = do
    st <- get
    case lookup i st of
        Just x -> return x
        Nothing -> throwError $ "Undeclared identifier: " ++ i
-- retrieving a function
eval (Node (IdToken i) args) = do
    st <- get
    argVals <- traverse eval args
    let numArgs = length args
    case lookup i st of
        Just (FuncVal arity fv)
            | numArgs /= arity -> throwError $ "Expected: " ++ show arity ++ " arguments in " ++ i ++ "\nActual: " ++ show numArgs
            | Just f <- patternMatch argVals fv ->
                case evalState (runExceptT (f argVals)) st of
                    Left e -> throwError e
                    Right val -> return val
            | otherwise -> throwError "Unmatched pattern: "
        Nothing -> throwError $ "Undeclared identifier: " ++ i
        Just (FloatVal f) -> throwError $ "Tried to apply arguments to " ++ show f
        _ -> throwError $ "Tried to apply arguments to " ++ i
-- assigning a primitive type
eval (Node AssignToken [Node (IdToken i) [], right]) = do
    newVal <- eval right
    modify $ insert i newVal
    return newVal
-- assigning a function
eval (Node AssignToken [Node (IdToken i) params, expr]) = do
    st <- get
    let pattern =
            map
                ( \case
                    (Node (IdToken t) []) -> IdToken t
                    (Node (FloatToken t) []) -> FloatToken t
                    _ -> error "Argument error."
                )
                params
        func args = do
            let bound =
                    mapMaybe
                        ( \case
                            (Node (IdToken t) [], x) -> Just (t, x)
                            _ -> Nothing
                        )
                        (zip params args)
            fSt <- get
            put $ union (fromList bound) fSt
            eval expr
        fv = case lookup i st of
            Just (FuncVal arity list) -> FuncVal arity $ upsert list (pattern, func)
            _ -> FuncVal (length params) [(pattern, func)]
    modify $ insert i fv
    return fv
  where
    upsert [] (k, v) = [(k, v)]
    upsert ((key, val) : list) (newKey, newVal)
        | key == newKey = (newKey, newVal) : list
        | otherwise = (key, val) : upsert list (newKey, newVal)
-- this should never happen unless I forgot to implement something
eval ast = throwError $ "Failed to evaluate:\n" ++ drawTree (fmap show ast)
