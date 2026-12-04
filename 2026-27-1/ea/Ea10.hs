module Ea10 where

import Data.Char
import Data.Monoid
import Control.Applicative
import Control.Monad
import Control.Monad.State
import Control.Monad.Except

-- Minimal subset of Haskell, lambda calculus, calculator

data Op = Add | Sub | Mul | Div | Pow
  deriving (Show)

-- simply-typed
data Type = NumType | Fun Type Type
  deriving (Show, Eq)

data Expr
  = Lit Int
  | Op Op Expr Expr
  | Var String
  | Lam String Expr      -- \x -> e
  | App Expr Expr        -- f x               -- f x y ~ App (App (Var "f") (Var "x")) (Var "y")
  | Let String Type Expr Expr -- let x : t = e1 in e2
  deriving (Show)

type Parser a = StateT String (Except (Last String)) a

runParser :: Parser a -> String -> Either (Last String) a
runParser p s = runExcept (fst <$> runStateT p s)

runParser' :: Parser a -> String -> Either (Last String) (a, String)
runParser' p s = runExcept (runStateT p s)

parseError :: String -> Parser a
parseError e = throwError $ Last $ Just e

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = do
  s <- get
  case s of
    "" -> parseError "end of file when character expected"
    c:rest
      | p c -> do
        put rest
        return c
      | otherwise -> parseError $ [c] ++ " doesn't satisfy predicate"

char :: Char -> Parser ()
char c = void $ satisfy (== c)

string :: String -> Parser ()
string s = mapM_ char s

anyChar :: Parser Char
anyChar = satisfy (const True)

eof :: Parser ()
eof = do
  s <- get
  if null s then return () else parseError "end of file expected"

lookahead :: Parser a -> Parser a
lookahead p = do
  s <- get
  a <- p
  put s
  return a

parseLineComment :: Parser ()
parseLineComment = string "--" <* many (satisfy (/= '\n'))

parseBlockComment :: Parser ()
parseBlockComment = string "{-" <* helper
  where
    helper :: Parser ()
    helper =
      string "-}" <|>
      string "{-" <* helper <* helper <|>
      anyChar *> helper

parseWhiteSpace :: Parser ()
parseWhiteSpace =
  void $ many $
    parseLineComment <|> parseBlockComment <|> void (satisfy isSpace)

tok :: Parser a -> Parser a
tok p = p <* parseWhiteSpace

parseNat :: Parser Int
parseNat =
  foldl (\n c -> 10 * n + c) 0 . map digitToInt <$> some (satisfy isDigit)

parseLit :: Parser Int
parseLit = tok $
  (negate <$ char '-' <*> parseNat) <|>
  parseNat

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

parseIdent :: Parser String
parseIdent =
  (:) <$> satisfy isLower <*> many (satisfy isIdentChar)

keywords :: [String]
keywords = ["let", "in"]

parseVar :: Parser String
parseVar = tok $ do
  v <- parseIdent
  when (v `elem` keywords) $
    parseError "variable expected but got keyword"
  return v

plus :: Parser ()
plus = tok $ char '+'

minus :: Parser ()
minus = tok $ char '-'

times :: Parser ()
times = tok $ char '*'

slash :: Parser ()
slash = tok $ char '/'

hat :: Parser ()
hat = tok $ char '^'

backslash :: Parser ()
backslash = tok $ char '\\'

arrow :: Parser ()
arrow = tok $ string "->"

equals :: Parser ()
equals = tok $ char '='

keyword :: String -> Parser ()
keyword s = tok $ do
  string s
  lookahead (satisfy (not . isIdentChar))
  return ()

let_ :: Parser ()
let_ = keyword "let"

in_ :: Parser ()
in_ = keyword "in"

parenOpen :: Parser ()
parenOpen = tok $ char '('

parenClose :: Parser ()
parenClose = tok $ char ')'

parseAtom :: Parser Expr
parseAtom =
  Lit <$> parseLit <|>
  Var <$> parseVar <|>
  parenOpen *> parseExpr <* parenClose

parseApp :: Parser Expr
parseApp = do
  fun <- parseAtom
  args <- many parseAtom
  return $ foldl App fun args

parsePow :: Parser Expr
parsePow = Op Pow <$> parseApp <* hat <*> parsePow <|> parseApp

parseProd :: Parser Expr
parseProd = do
  first <- parsePow
  rest <- many $ (,) <$> (Mul <$ times <|> Div <$ slash) <*> parsePow
  return $ foldl (\e1 (op, e2) -> Op op e1 e2) first rest

parseSum :: Parser Expr
parseSum = do
  first <- parseProd
  rest <- many $ (,) <$> (Add <$ plus <|> Sub <$ minus) <*> parseProd
  return $ foldl (\e1 (op, e2) -> Op op e1 e2) first rest

parseTypeAtom :: Parser Type
parseTypeAtom =
  NumType <$ tok (string "Num") <|>
  parenOpen *> parseType <* parenClose

parseType :: Parser Type
parseType =
  Fun <$> parseTypeAtom <* arrow <*> parseType <|>
  parseTypeAtom

parseExpr :: Parser Expr
parseExpr =
  Lam <$ backslash <*> parseVar <* arrow <*> parseExpr <|>
  Let <$ let_ <*> parseVar <* tok (char ':') <*> parseType <* equals <*> parseExpr <* in_ <*> parseExpr <|>
  parseSum

parseFull :: Parser Expr
parseFull = parseWhiteSpace *> parseExpr <* eof

example :: String
example = " let x = 4 in \\y -> \\f -> let z = y + x in z + f 2 * y"
