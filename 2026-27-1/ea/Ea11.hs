module Ea11 where

import Data.List
import Data.Either
import Ea10 hiding (example)

data Value
  = Num Int
  | Closure String (Value -> Value)
  | VVar String
  | VOp Op Value Value
  | VApp Value Value

fromNum :: Value -> Int
fromNum (Num n) = n
fromNum _ = error "not num"

applyOp :: Op -> Int -> Int -> Int
applyOp Add = (+)
applyOp Sub = (-)
applyOp Mul = (*)
applyOp Div = div
applyOp Pow = (^)

-- normalization by evaluation

eval :: [(String, Value)] -> Expr -> Value
eval env (Lit n) = Num n
eval env (Op op e1 e2) = case (eval env e1, eval env e2) of
  (Num n1, Num n2) -> Num (applyOp op n1 n2)
  (val1, val2) -> VOp op val1 val2
eval env (Var v) = case lookup v env of
  Nothing -> error "variable not in scope"
  Just val -> val
eval env (Lam v e) = Closure v $ \val -> eval ((v, val) : env) e
eval env (App e1 e2) = case (eval env e1, eval env e2) of
  (Closure _ f, val) -> f val
  (fun, arg) -> VApp fun arg
eval env (Let v _ e1 e2) = eval ((v, eval env e1) : env) e2

freshName :: [String] -> String -> String
freshName names name
  | name `elem` names = freshName names (name ++ "'")
  | otherwise = name

quote :: [String] -> Value -> Expr
quote names (Num n) = Lit n
quote names (Closure v f) = Lam v' $ quote (v':names) (f (VVar v'))
  where
    v' = freshName names v
quote names (VVar v) = Var v
quote names (VOp op val1 val2) = Op op (quote names val1) (quote names val2)
quote names (VApp fun arg) = App (quote names fun) (quote names arg)

normalize :: Expr -> Expr
normalize e = quote [] (eval [] e)

example :: String
example = "(\\x -> (\\y -> \\x -> y) x)"
-- f x = const x
-- f x = (\x y -> x) x
-- f x y = x
-- f = const

-- full normalization
-- \x -> 10 + x



-- bidirectional type checking

check :: [(String, Type)] -> Expr -> Type -> Either String ()
check env (Lam v e) (Fun dom cod) = do
  check ((v, dom) : env) e cod
check env (Let v t e1 e2) t' = do
  check env e1 t
  check ((v, t) : env) e2 t'
check env e t = do
  t' <- infer env e
  if t == t'
    then return ()
    else Left $ "expected " ++ show t ++ " but got " ++ show t'

infer :: [(String, Type)] -> Expr -> Either String Type
infer env (Lit n) = return NumType
infer env (Op op e1 e2) = do
  check env e1 NumType
  check env e2 NumType
  return NumType
infer env (Var v) = case lookup v env of
  Nothing -> Left $ "variable " ++ v ++ " not in scope"
  Just t -> return t
infer env (Lam v e) = Left $ "cannot infer lambda"
infer env (App e1 e2) = do
  t <- infer env e1
  case t of
    Fun dom cod -> do
      check env e2 dom
      return cod
    _ -> Left $ "expected function"
infer env (Let v t e1 e2) = do
  check env e1 t
  infer ((v, t) : env) e2

example' :: String
example' = "let f : Num -> Num = \\x -> x + 10 in f f"



-- defunctionalization
data Value'
  = Num' Int
  | Closure' String [(String, Value')] Expr
  | VVar' String
  | VOp' Op Value' Value'
  | VApp' Value' Value'



eval' :: [(String, Value')] -> Expr -> Value'
eval' env (Lit n) = Num' n
eval' env (Op op e1 e2) = case (eval' env e1, eval' env e2) of
  (Num' n1, Num' n2) -> Num' (applyOp op n1 n2)
  (val1, val2) -> VOp' op val1 val2
eval' env (Var v) = case lookup v env of
  Nothing -> error "variable not in scope"
  Just val -> val
eval' env (Lam v e) = Closure' v env e
eval' env (App e1 e2) = case (eval' env e1, eval' env e2) of
  (Closure' v env' e', val) -> eval' ((v, val) : env') e'
  (fun, arg) -> VApp' fun arg
eval' env (Let v _ e1 e2) = eval' ((v, eval' env e1) : env) e2


quote' :: [String] -> Value' -> Expr
quote' names (Num' n) = Lit n
quote' names (Closure' v env e) =
  Lam v' $ quote' (v':names) (eval' ((v, VVar' v') : env) e)
  where
    v' = freshName names v
quote' names (VVar' v) = Var v
quote' names (VOp' op val1 val2) = Op op (quote' names val1) (quote' names val2)
quote' names (VApp' fun arg) = App (quote' names fun) (quote' names arg)


normalize' :: Expr -> Expr
normalize' e = quote' [] (eval' [] e)
