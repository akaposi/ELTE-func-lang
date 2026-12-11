{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-name-shadowing -Wno-unused-matches -Wno-unrecognised-pragmas -Wincomplete-patterns #-}
module Gy12 where

import Control.Monad.State
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.Writer
import Control.Monad.IO.Class
import Data.List hiding (singleton)
import Data.Bifunctor
import Data.Bitraversable
import Control.Monad
import Data.Functor
import Data.Char
import Data.Foldable hiding ( asum )
import GHC.Stack
import Debug.Trace

{-# ANN module "HLint: ignore Evaluate" #-}
{-# ANN module "HLint: ignore Use ++" #-}


-- Task 1

data Heap a = Node (Heap a) a (Heap a) | Empty
    deriving (Show, Eq)

singleton :: a -> Heap a
singleton a = Node Empty a Empty

instance Functor Heap where
  fmap :: (a -> b) -> Heap a -> Heap b
  fmap f Empty = Empty
  fmap f (Node hl a hr) = Node (fmap f hl) (f a) (fmap f hr)

instance Foldable Heap where
  foldMap :: Monoid m => (a -> m) -> Heap a -> m
  foldMap f Empty = mempty
  foldMap f (Node hl a hr) = foldMap f hl <> f a <> foldMap f hr

instance Traversable Heap where
  traverse :: Applicative f => (a -> f b) -> Heap a -> f (Heap b)
  traverse f Empty = pure Empty
  traverse f (Node hl a hr) = Node <$> traverse f hl <*> f a <*> traverse f hr

h1 :: Heap Int
h1 = Node Empty 1 Empty

h2 :: Heap Char
h2 = Node (Node (singleton 'h') 'e' (Node (singleton 'l') 'l' (singleton 'o'))) ' ' (Node (Node (singleton 'w') 'o' (singleton 'r')) 'l' (singleton 'd'))

h3 :: Heap Bool
h3 = Node (singleton False) True h3

verifyInvariant :: Ord a => Heap a -> Bool
verifyInvariant Empty = True
verifyInvariant (Node Empty a Empty) = True
verifyInvariant (Node Empty a hr) = minimum hr >= a && verifyInvariant hr
verifyInvariant (Node hl a Empty) = minimum hl >= a && verifyInvariant hl
verifyInvariant (Node hl@(Node hll al hlr) a hr@(Node hrl ar hrr)) = verifyInvariant hl && verifyInvariant hr && al >= a && ar >= a

-- >>> not (verifyInvariant h2)
-- True

heapDepth :: (Ord a, Num a) => Heap b -> a
heapDepth Empty = 0
heapDepth (Node hl _ hr) = 1 + max (heapDepth hl) (heapDepth hr)

-- >>> heapDepth h2 == 4
-- True


-- Task 2

type NAV a = ReaderT [(String, (Int, Int))] (StateT [String] IO) a  

runNAV navMonad initialState initialReader = runStateT (runReaderT navMonad initialReader) initialState

audit :: String -> NAV Int
audit ember = do
  navDB <- ask
  case lookup ember navDB of
    Nothing -> do
      liftIO $ putStrLn $ ember ++ " adót csal"
      return 0
    Just (fizetendo, fizetett) -> return $ max 0 (fizetendo - fizetett)

-- >>> runNAV (audit "Artúr") ["Pisti", "Gyuszi"] [("Gergő", (10, 0)), ("Pisti", (10, 9)), ("Artúr", (100, 101))]
-- (0,["Pisti","Gyuszi"])

payTaxes :: String -> NAV Int
payTaxes ember = do
  line <- liftIO getLine
  let n = read line :: Int
  navDB <- ask
  case lookup ember navDB of
    Nothing -> do
      liftIO $ putStrLn $ ember ++ show n ++ " Ft visszatérítést kap"
      return $ negate n
    Just (fizetendo, fizetett) -> do
      eredmeny <- local ((ember, (fizetendo, fizetett + n)) : ) (audit ember)
      case eredmeny of
        0 -> case fizetendo < fizetett + n of
          True -> do
            liftIO $ putStrLn $ ember ++ " " ++ show (abs(fizetendo - (fizetett + n))) ++ " Ft visszetérítést kap"
            return $ fizetendo - (fizetett + n)
          False -> do
            liftIO $ putStrLn $ ember ++ "-nak/nek nem kell adót fizetnie"
            return 0
        _ -> return eredmeny

-- >>> runNAV (payTaxes "Pisti") ["Pisti", "Gyuszi"] [("Gergő", (10, 0)), ("Pisti", (10, 9)), ("Artúr", (100, 101))]

-- Utils

stackTrace :: HasCallStack => String
stackTrace = concatMap
  (\(fun, s) -> "\tcall to '" ++ fun ++ "' at line " ++ show (srcLocStartLine s) ++ ", column " ++ show (srcLocStartCol s) ++ "\n") $
  getCallStack callStack

printRest :: Parser ()
printRest = get >>= traceM

evalProgram :: (MonadError InterpreterError m, MonadState Env m) => [Statement] -> m ()
evalProgram = mapM_ evalStatement

runProgramT :: Monad m => [Statement] -> m (Either InterpreterError Env)
runProgramT = runExceptT . flip execStateT [] . evalProgram

runProgram :: [Statement] -> Either InterpreterError Env
runProgram = runExcept . flip execStateT [] . evalProgram

runProgramPretty :: [Statement] -> IO ()
runProgramPretty sts = do
  res <- runProgramT sts
  case res of
    Right env -> forM_ env $ \(var, val) -> putStrLn $ var ++ " == " ++ show val
    Left err -> putStrLn (message err)

parseAndRunProgram :: String -> IO ()
parseAndRunProgram s = do
  Right r <- bitraverse fail pure (parseProgram s)
  runProgramPretty r

run :: String -> Env
run s = case parseProgram s of
  Right sts -> case runProgram sts of
    Right e -> e
    _ -> error "interpreter error"
  _ -> error "parse error"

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

asum :: MonadError e m => e -> [m a] -> m a
asum e = foldr (<|>) (throwError e)

-- Primitívek

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = get >>= \case
  (c:cs) | p c -> c <$ put cs
  _            -> throwError "satisfy: condition not met or string empty"

eof :: Parser ()
eof = get >>= \s -> (<|> throwError ("eof: String not empty. Remaining string: "  ++ s)) (guard $ null s)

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
  | Exp :<= Exp
  | Exp :< Exp
  | Not Exp              -- not e
  | Sign Exp             -- sign e
  deriving (Eq, Show)

instance Num Exp where
  (+) = (:+)
  (*) = (:*)
  abs x = x * signum x
  (-) = (:-)
  fromInteger = IntLit . fromInteger
  signum = Sign

instance Fractional Exp where
  (/) = (:/)
  fromRational = FloatLit . fromRational

{-
+--------------------+--------------------+--------------------+
| Operátor neve      | Kötési irány       | Kötési erősség     |
+--------------------+--------------------+--------------------+
| not, sign          | Prefix             | 20                 |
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
| <=                 | Nincs              | 9                  |
+--------------------+--------------------+--------------------+
| <                  | Nincs              | 8                  |
+--------------------+--------------------+--------------------+
| $                  | Jobbra             | 6                  |
+--------------------+--------------------+--------------------+

-}

keywords :: [String]
keywords = ["true", "false", "not", "sign", "if", "then", "do", "for", "lam", "end", "while", "for"]

pNonKeyword :: Parser String
pNonKeyword = do
  res <- tok $ some (satisfy isLetter)
  res <$ (guard (res `notElem` keywords) <|> throwError "pNonKeyword: parsed a keyword")

pKeyword :: String -> Parser ()
pKeyword = string'

pAtom :: Parser Exp
pAtom = asum "pAtom: no atom matched" [
  FloatLit <$> float',
  IntLit <$> integer',
  BoolLit True <$ pKeyword "true",
  BoolLit False <$ pKeyword "false",
  LamLit <$> (pKeyword "lam" *> pNonKeyword) <*> (string' "->" *> pExp),
  Var <$> pNonKeyword,
  between (char' '(') pExp (char' ')')
             ]

pNot :: Parser Exp
pNot = (Not <$> (pKeyword "not" *> pNot)) <|> (Sign <$> (pKeyword "sign" *> pNot)) <|> pAtom

pMul :: Parser Exp
pMul = chainr1 pNot ((:*) <$ char' '*')

pDiv :: Parser Exp
pDiv = chainl1 pMul ((:/) <$ char' '/')

pAdd :: Parser Exp
pAdd = chainr1 pDiv ((:+) <$ char' '+')

pMinus :: Parser Exp
pMinus = chainl1 pAdd ((:-) <$ char' '-')

pLTEQ :: Parser Exp
pLTEQ = nonAssoc (:<=) pEq (string' "<=") 

pLT :: Parser Exp
pLT = nonAssoc (:<) pLTEQ (string' "<")

pEq :: Parser Exp
pEq = nonAssoc (:==) pMinus (string' "==")

pDollar :: Parser Exp
pDollar = chainr1 pLT ((:$) <$ char' '$')

pExp :: Parser Exp -- táblázat legalja
pExp = pDollar

-- Állítások: értékadás, elágazások, ciklusok
data Statement
  = If Exp [Statement]        -- if e then p end
  | While Exp [Statement]     -- while e do p end
  | Assign String Exp         -- v := e
  | For Statement Exp Statement [Statement]
  deriving (Eq, Show)

program :: Parser [Statement]
program = tok $ many (statement <* char' ';')


statement :: Parser Statement
statement = asum "statement: no statement matched" [sIf, sWhile, sAssign, sFor]

sIf :: Parser Statement
sIf = If <$> (pKeyword "if" *> pExp) <*> (pKeyword "then" *> program <* pKeyword "end")

sWhile :: Parser Statement
sWhile = While <$> (pKeyword "while" *> pExp) <*> (pKeyword "do" *> program <* pKeyword "end")

sAssign :: Parser Statement
sAssign = Assign <$> pNonKeyword <*> (pKeyword ":=" *> pExp)

sFor :: Parser Statement
sFor = do
  pKeyword "for"
  char' '('
  st1 <- statement
  char' ','
  exp <- pExp
  char' ','
  st2 <- statement
  char' ')'
  pKeyword "do"
  sts <- program
  pKeyword "end"
  return $ For st1 exp st2 sts

-- >>> parseProgram "for (x := 10 , x < 10 , x := x + 1) do end;"
-- Right [For (Assign "x" (IntLit 10)) (Var "x" :< IntLit 10) (Assign "x" (Var "x" :+ IntLit 1)) []]

-- >>> parseProgram "x := 1; y := x + 2;"
-- Right [Assign "x" (IntLit 1),Assign "y" (Var "x" :+ IntLit 2)]

-- >>> parseProgram "x := 10; x := x == 10;"
-- Right [Assign "x" (IntLit 10),Assign "x" (Var "x" :== IntLit 10)]


{-

A mintavizsga2 hibás leírású volt a <= nem lehet a < előtt parseolásnál, ezt kellett megcserélni a műkódéshez

-}

parseProgram :: String -> Either String [Statement]
parseProgram s = case runParser (topLevel program) s of
  Left e -> Left e
  Right (x,_) -> Right x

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
  = TypeError { message :: String } -- típushiba üzenettel
  | ScopeError { message :: String } -- variable not in scope üzenettel
  | DivByZeroError { message :: String } -- 0-val való osztás hibaüzenettel
  deriving (Eq, Show)

-- Értékeljünk ki egy kifejezést!
evalExp :: (HasCallStack, MonadError InterpreterError m) => Exp -> Env -> m Val
evalExp exp env = case exp of
  IntLit i -> return (VInt i)
  FloatLit f -> return (VFloat f)
  BoolLit b -> return (VBool b)
  LamLit s e -> return (VLam s env e)
  Not e -> evalExp e env >>= \case
    VBool b -> return (VBool $ not b)
    _       -> throwError (TypeError $ "Type error in the operand of not\nSTACK TRACE:\n" ++ stackTrace)
  Sign e -> evalExp e env >>= \case
    VInt i -> return (VInt $ signum i)
    VFloat f -> return (VFloat $ signum f)
    _       -> throwError (TypeError $ "Type error in the operand of sign\nSTACK TRACE:\n" ++ stackTrace)
  Var str -> case lookup str env of
    Just v -> return v
    Nothing -> throwError (ScopeError $ "Variable not in scope: " ++ str ++ "\nSTACK TRACE:\n" ++ stackTrace)
  e1 :+ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt i1, VInt i2) -> return (VInt (i1 + i2))
      (VFloat f1, VFloat f2) -> return (VFloat (f1 + f2))
      _ -> throwError (TypeError $ "Type error in the operands of +\nSTACK TRACE:\n" ++ stackTrace)
  e1 :- e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt i1, VInt i2) -> return (VInt (i1 - i2))
      (VFloat f1, VFloat f2) -> return (VFloat (f1 - f2))
      _ -> throwError (TypeError $ "Type error in the operands of -\nSTACK TRACE:\n" ++ stackTrace)
  e1 :* e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt i1, VInt i2) -> return (VInt (i1 * i2))
      (VFloat f1, VFloat f2) -> return (VFloat (f1 * f2))
      _ -> throwError (TypeError $ "Type error in the operands of *\nSTACK TRACE:\n" ++ stackTrace)
  e1 :/ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt i1, VInt 0) -> throwError (DivByZeroError $ "Cannot divide by integer zero\nSTACK TRACE:\n" ++ stackTrace)
      (VInt i1, VInt i2) -> return (VInt (div i1 i2))
      (VFloat f1, VFloat f2) | abs f2 < 0.0001 -> throwError (DivByZeroError $ "Cannot divide by float zero\nSTACK TRACE:\n" ++ stackTrace)
      (VFloat f1, VFloat f2) -> return (VFloat (f1 / f2))
      _ -> throwError (TypeError $ "Type error in the operands of /\nSTACK TRACE:\n" ++ stackTrace)
  e1 :== e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt i1, VInt i2) -> return (VBool (i1 == i2))
      (VFloat f1, VFloat f2) -> return (VBool (f1 == f2))
      (VBool b1, VBool b2) -> return (VBool (b1 == b2))
      _ -> throwError (TypeError $ "Type error in the operands of ==\nSTACK TRACE:\n" ++ stackTrace)
  e1 :$ e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case v1 of
      (VLam s env' e) -> evalExp e ((s, v2) : env')
      _ -> throwError (TypeError $ "Type error in the operands of function application\nSTACK TRACE:\n" ++ stackTrace)
  e1 :<= e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VBool $ n1 <= n2
      (VFloat f1, VFloat f2) -> return $ VBool $ f1 <= f2
      _ -> throwError (TypeError $ "Type error in the operands of <=\nSTACK TRACE:\n" ++ stackTrace)
  e1 :< e2 -> do
    v1 <- evalExp e1 env
    v2 <- evalExp e2 env
    case (v1, v2) of
      (VInt n1, VInt n2) -> return $ VBool $ n1 < n2
      (VFloat f1, VFloat f2) -> return $ VBool $ f1 < f2
      _ -> throwError (TypeError $ "Type error in the operands of <\nSTACK TRACE:\n" ++ stackTrace)

updateEnv :: Env -> String -> Val -> Env
updateEnv [] s v = [(s,v)]
updateEnv ((s', v'):xs) s v
  | s == s' = (s, v) : xs
  | otherwise = (s', v') : updateEnv xs s v

inBlockScope :: MonadState Env m => m a -> m a
inBlockScope f = do
  env <- get
  a <- f
  modify (take (length env))
  pure a

-- Állítás kiértékelésénér egy state-be eltároljuk a jelenlegi környezetet
evalStatement :: (HasCallStack, MonadError InterpreterError m, MonadState Env m) => Statement -> m ()
evalStatement st = case st of
  Assign x e -> do
    env <- get
    v <- evalExp e env
    put (updateEnv env x v)
  If e sts -> do
    env <- get
    v1 <- evalExp e env
    case v1 of
      VBool True -> inBlockScope $ evalProgram sts
      VBool _ -> pure ()
      _ -> throwError (TypeError $ "Type error in the condition of 'if'\nSTACK TRACE:\n" ++ stackTrace)
  While e sts -> do
    env <- get
    v1 <- evalExp e env
    case v1 of
      VBool True -> do
        inBlockScope $ evalProgram sts
        evalStatement (While e sts)
      VBool _ -> pure ()
      _ -> throwError (TypeError $ "Type error in the condition of 'while'\nSTACK TRACE:\n" ++ stackTrace)
  For st1 exp st2 prog -> do
    env <- get
    evalStatement st1
    env' <- get
    v <- evalExp exp env'
    case v of
      VBool True -> do
        inBlockScope $ evalProgram prog
        evalStatement st2
        evalStatement (While exp (prog ++ [st2])) --- Itt apró változtatás történ az órai megoldáshoz képest, a for ciklus létrehozó statementje csak egyzer fut le, tuána while ciklusként futtatjuk, mert effektíve az
        modify (take (length env))
      VBool _ -> modify (take (length env))
      _ -> throwError $ TypeError "Type error in for"



-- >>> run "y := 0; for (x := 0 , x < 10 , x := x + 1) do y := y + x; end;"
-- [("y",VInt 45)]
