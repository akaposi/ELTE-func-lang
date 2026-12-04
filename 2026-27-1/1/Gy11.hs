{-# LANGUAGE LambdaCase #-}
module Gy11 where

import Control.Monad.State
import Control.Monad.Except
import Data.List
import Data.Bifunctor
import Control.Monad
import Data.Functor
import Data.Char
import Data.Foldable
import Control.Exception (throw)
import Foreign.C (throwErrno)
import Control.Monad.Trans.Except (throwE)
import Documentation.Haddock.Types (Namespace(Type))

-- Parser

type Parser a = StateT String (Except String) a

runParser :: Parser a -> String -> Either String (a, String)
runParser p s = runExcept (runStateT p s)

(<|>) :: MonadError e m => m a -> m a -> m a
f <|> g = catchError f (const g)
infixl 3 <|>

optional :: MonadError e m => m a -> m (Maybe a)
optional f = Just <$> f <|> pure Nothing

many :: MonadError e m => m a -> m [a]
many p = some p <|> pure []

some :: MonadError e m => m a -> m [a]
some p = (:) <$> p <*> many p

-- Primitívek

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = get >>= \case
  (c:cs) | p c -> c <$ put cs
  _            -> throwError "satisfy: condition not met or string empty"

eof :: Parser ()
eof = get >>= (<|> throwError "eof: String not empty") . guard . null

char :: Char -> Parser ()
char c = void $ satisfy (== c) <|> throwError ("char: not equal to " ++ [c])

anyChar :: Parser Char
anyChar = satisfy (const True)

digit :: Parser Int
digit = digitToInt <$> satisfy isDigit <|> throwError "digit: Not a digit"

string :: String -> Parser ()
string str = mapM_ (\c -> char c <|> throwError ("string: mismatch on char " ++ [c] ++ " in " ++ str)) str

between :: Parser left -> Parser a -> Parser right -> Parser a
between l a r = l *> a <* r

natural :: Parser Int
natural = foldl1 (\acc a -> acc * 10 + a) <$> (some (digitToInt <$> satisfy isDigit) <|> throwError "natural: number had no digits")

integer :: Parser Int
integer = maybe id (const negate) <$> optional (char '-') <*> natural

float :: Parser Double
float = do
    s <- maybe id (const negate) <$> optional (char '-')
    i <- natural
    char '.' <|> throwError "float: No digit separator"
    r <- foldr1 (\a acc -> a + acc / 10) <$> some (fromIntegral <$> digit)
    pure $ s (r / 10 + fromIntegral i)

sepBy1 :: Parser a -> Parser delim -> Parser {- nem üres -} [a]
sepBy1 p delim = (:) <$> (p <|> throwError "sepBy1: no elements")
                     <*> ((delim *> sepBy p delim) <|> pure [])

sepBy :: Parser a -> Parser delim -> Parser [a]
sepBy p delim = sepBy1 p delim <|> pure []

-- Whitespace-k elhagyása
ws :: Parser ()
ws = void $ many $ satisfy isSpace

-- Tokenizálás: whitespace-ek elhagyása
tok :: Parser a -> Parser a
tok p = p <* ws

topLevel :: Parser a -> Parser a
topLevel p = ws *> tok p <* eof

-- A tokenizált parsereket '-al szoktuk jelölni

natural' :: Parser Int
natural' = tok natural

integer' :: Parser Int
integer' = tok integer

float' :: Parser Double
float' = tok float

char' :: Char -> Parser ()
char' c = tok $ char c

string' :: String -> Parser ()
string' str = tok $ string str

rightAssoc :: (a -> a -> a) -> Parser a -> Parser sep -> Parser a
rightAssoc f p sep = chainr1 p (f <$ sep)

leftAssoc :: (a -> a -> a) -> Parser a -> Parser sep -> Parser a
leftAssoc f p sep = chainl1 p (f <$ sep)

nonAssoc :: (a -> a -> a) -> Parser a -> Parser sep -> Parser a
nonAssoc f pa psep = do
  exps <- sepBy1 pa psep
  case exps of
    [e] -> pure e
    [e1, e2] -> pure (f e1 e2)
    _ -> throwError "nonAssoc: too many or too few associations"

chainr1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainr1 v op = do
  val <- v
  ( do
      opr <- op
      res <- chainr1 v op
      pure (opr val res)
    )
    <|> pure val

chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 v op = v >>= parseLeft
  where
    parseLeft val =
      ( do
          opr <- op
          val2 <- v
          parseLeft (opr val val2)
      )
        <|> pure val

-- Kifejezésnyelv
data Exp
  = IntLit Int           -- 1 2 ...
  | FloatLit Double      -- 1.0 2.11 ...
  | BoolLit Bool         -- true false
  | Var String           -- x y ...
  | LamLit String Exp    -- \x -> e
  | Exp :+ Exp           -- e1 + e2
  | Exp :* Exp           -- e1 * e2
  | Exp :- Exp           -- e1 - e2
  | Exp :/ Exp           -- e1 / e2
  | Exp :== Exp          -- e1 == e2
  | Exp :$ Exp           -- e1 $ e2
  | Not Exp              -- not e
  deriving (Eq, Show)

{-
+--------------------+--------------------+--------------------+
| Operátor neve      | Kötési irány       | Kötési erősség     |
+--------------------+--------------------+--------------------+
| not                | Prefix             | 20                 |
+--------------------+--------------------+--------------------+
| *                  | Jobbra             | 18                 |
+--------------------+--------------------+--------------------+
| /                  | Balra              | 16                 |
+--------------------+--------------------+--------------------+
| +                  | Jobbra             | 14                 |
+--------------------+--------------------+--------------------+
| -                  | Balra              | 12                 |
+--------------------+--------------------+--------------------+
| ==                 | Nincs              | 10                 |
+--------------------+--------------------+--------------------+
| $                  | Jobbra             | 8                  |
+--------------------+--------------------+--------------------+

-}

keywords :: [String]
keywords = ["true", "false", "not", "while", "if", "do", "end"]

pNonKeyword :: Parser String
pNonKeyword = do
  res <- tok $ some (satisfy isLetter)
  res <$ (guard (res `notElem` keywords) <|> throwError "pNonKeyword: parsed a keyword")

pKeyword :: String -> Parser ()
pKeyword = string'

pAtom :: Parser Exp
pAtom = asum [
  FloatLit <$> float',
  IntLit <$> integer',
  BoolLit True <$ pKeyword "true",
  BoolLit False <$ pKeyword "false",
  LamLit <$> (pKeyword "lam" *> pNonKeyword) <*> (string' "->" *> pExp),
  Var <$> pNonKeyword,
  between (char' '(') pExp (char' ')')
             ] <|> throwError "pAtom: no literal, var or bracketed matches"

pNot :: Parser Exp
pNot = (Not <$> (pKeyword "not" *> pNot)) <|> pAtom

pMul :: Parser Exp
pMul = chainr1 pNot ((:*) <$ char' '*')

pDiv :: Parser Exp
pDiv = chainl1 pMul ((:/) <$ char' '/')

pAdd :: Parser Exp
pAdd = chainr1 pDiv ((:+) <$ char' '+')

pMinus :: Parser Exp
pMinus = chainl1 pAdd ((:-) <$ char' '-')

pEq :: Parser Exp
pEq = nonAssoc (:==) pMinus (string' "==")

pDollar :: Parser Exp
pDollar = chainr1 pEq ((:$) <$ char' '$')

pExp :: Parser Exp -- táblázat legalja
pExp = pDollar

-- Állítások: értékadás, elágazások, ciklusok
data Statement
  = If Exp [Statement]        -- if e then p end
  | While Exp [Statement]     -- while e do p end
  | Assign String Exp         -- v := e
  deriving (Eq, Show)

-- Írjunk ezekre parsereket!
-- Egy programkód egyes sorait ;-vel választjuk el

program :: Parser [Statement]
program = sepBy statement (char' ';')
--many (statement <* char' ';')

statement :: Parser Statement
statement = sIf <|> sWhile <|> sAssign

sIf :: Parser Statement
sIf = do
  pKeyword "if"
  e <- pExp
  pKeyword "then"
  p <- program
  pKeyword "end"
  return $ If e p


sWhile :: Parser Statement
sWhile = do
  pKeyword "while"
  e <- pExp
  pKeyword "do"
  p <- program
  pKeyword "end"
  return $ While e p

sAssign :: Parser Statement
sAssign = do
  v <- pNonKeyword
  string' ":="
  e <- pExp
  return $ Assign v e

parseProgram :: String -> Either String [Statement]
parseProgram s = case runParser (topLevel program) s of
  Left e -> Left e
  Right (x,_) -> Right x

-- >>> parseProgram "x := 1; y := x + 2;"
-- Right [Assign "x" (IntLit 1),Assign "y" (Var "x" :+ IntLit 2)]
-- >>> parseProgram "if true then x := 2 + 2 end;"
-- Right [If (BoolLit True) [Assign "x" (IntLit 2 :+ IntLit 2)]]


-- Interpreter
-- Kiértékelt értékek típusa:
data Val
  = VInt Int              -- int kiértékelt alakban
  | VFloat Double         -- double kiértékelt alakban
  | VBool Bool            -- bool kiértékelt alakban
  | VLam String Env Exp   -- lam kiértékelt alakban
  deriving (Eq, Show)

type Env = [(String, Val)] -- a jelenlegi környezet

data InterpreterError
  = TypeError String -- típushiba üzenettel
  | ScopeError String -- variable not in scope üzenettel
  | DivByZeroError String -- 0-val való osztás hibaüzenettel
  deriving (Eq, Show)

-- Az interpreter típusát nem adjuk meg explicit, hanem használjuk a monád transzformerek megkötéseit!
-- Értékeljünk ki egy kifejezést!
evalExp :: MonadError InterpreterError m => Exp -> Env -> m Val
evalExp exp env = case exp of
  IntLit n -> return $ VInt n
  FloatLit d -> return $ VFloat d
  BoolLit b -> return $ VBool b
  Var v -> case lookup v env of
    (Just x) -> return x
    _ -> throwError $ ScopeError "Variable not in scope"
  LamLit str exp -> return $ VLam str env exp
  e1 :+ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VInt (n1 + n2)
      (VFloat n1, VFloat n2) -> return $ VFloat (n1 + n2)
      _ -> throwError $ TypeError "Error in addition"
  e1 :* e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VInt (n1 * n2)
      (VFloat n1, VFloat n2) -> return $ VFloat (n1 * n2)
      _ -> throwError $ TypeError "Error in mul"
  e1 :- e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VInt (n1 - n2)
      (VFloat n1, VFloat n2) -> return $ VFloat (n1 - n2)
      _ -> throwError $ TypeError "Error in minus"
  e1 :/ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (_, VInt 0) -> throwError $ DivByZeroError "Int 0"
      (_, VFloat 0) -> throwError $ DivByZeroError "Float 0"
      (VInt n1, VInt n2) -> return $ VInt (n1 `div` n2)
      (VFloat n1, VFloat n2) -> return $ VFloat (n1 / n2)
      _ -> throwError $ TypeError "Error in div"
  e1 :== e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VBool $ n1 == n2
      (VFloat d1, VFloat d2) -> return $ VBool $ d1 == d2
      (VBool b1, VBool b2) -> return $ VBool $ b1 == b2
      _ -> throwError $ TypeError "Error in equality"
  e1 :$ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VLam x env' exp, a) -> evalExp exp ((x, a) : env')
      _ -> throwError $ TypeError "Not lam"
  Not e -> do
    v <- evalExp e env
    case v of
      VBool v -> return $ VBool (not v)
      _ -> throwError $ TypeError "Not not gud"

-- >>> runExcept (evalExp ((IntLit 3) :/ (FloatLit 1)) [])
-- Left (TypeError "Error in div")

-- Állítás kiértékelésénér egy state-be eltároljuk a jelenlegi környezetet
evalStatement :: (MonadError InterpreterError m, MonadState Env m) => Statement -> m ()
evalStatement stat = case stat of
  If exp sts -> do
    env <- get
    e <- evalExp exp env
    case e of
      (VBool True) -> inBlockScope sts
      (VBool False) -> pure ()
      _ -> throwError $ TypeError "Not bool in if"
  While exp sts -> do
    env <- get
    e <- evalExp exp env
    case e of
      (VBool True) -> do
        inBlockScope sts
        evalStatement (While exp sts)
      (VBool False) -> pure ()
      _ -> throwError $ TypeError "While not bool"
  Assign v exp -> do
    env <- get
    e <- evalExp exp env
    modify (updateAt (v, e))

updateAt :: (String, Val) -> Env -> Env
updateAt kv@(key, val) [] = [kv]
updateAt (key, val) (kv@(k, v) : ls)
  | key == k = (k, val) : ls
  | otherwise = kv : updateAt (key, val) ls
    
inBlockScope :: (MonadError InterpreterError m, MonadState Env m) => [Statement] -> m ()
inBlockScope sts = do
  envBefore <- get
  evalProgram sts
  modify (take (length envBefore))

evalProgram :: (MonadError InterpreterError m, MonadState Env m) => [Statement] -> m ()
evalProgram = mapM_ evalStatement

-- >>> parseProgram "x := 1; while x == 1 do x := x + 1 end;"
-- Right [Assign "x" (IntLit 1),While (Var "x" :== IntLit 1) [Assign "x" (Var "x" :+ IntLit 1)]]

-- >>> runExceptT (runStateT (evalProgram [Assign "x" (IntLit 1),While (Var "x" :== IntLit 1) [Assign "x" (Var "x" :+ IntLit 1)]]) [])
-- Right ((),[("x",VInt 2)])

-- Egészítsük ki a nyelvet egy print állítással (hint: MonadIO megkötés)
-- Egészítsük ki a nyelvet más típusokkal (tuple, either stb)
