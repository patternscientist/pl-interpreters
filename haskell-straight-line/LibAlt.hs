{-# LANGUAGE OverloadedStrings #-}
module Lib where

-- Straight-Line Program Interpreter (refactored to a modular transformer stack)
-- Author: DDPJR @patternscientist (refactor w/ transformers & parser cleanup)

import           Control.Applicative        ((<|>), many')
import           Control.Monad              (when)
import           Control.Monad.State.Strict (State, get, put, modify, runState)
import           Control.Monad.Writer.Strict(WriterT(..), tell, runWriterT)
import           Control.Monad.Except       (ExceptT(..), MonadError(..))
import qualified Data.Map.Strict            as M
import qualified Data.Text                  as T
import           Data.Attoparsec.Text       (Parser, parseOnly, string, char
                                            , skipSpace, decimal, letter, digit
                                            , endOfInput)
import           Data.Attoparsec.Combinator (lookAhead, sepBy)

-- ============
--   Syntax
-- ============

type ID    = T.Text
type Table = M.Map ID Int

data Binop = Plus | Minus | Times | Div
  deriving (Show, Eq)

data Stm
  = CompoundStm Stm Stm
  | AssignStm   ID  Expr
  | PrintStm    [Expr]
  deriving (Show, Eq)

data Expr
  = IdExpr   ID
  | NumExpr  Int
  | OpExpr   Expr Binop Expr
  | EseqExpr Stm  Expr
  deriving (Show, Eq)

-- ============
--   Utilities
-- ============

-- maximum number of args to any print in a statement/expression
maxargs :: Stm -> Int
maxargs (CompoundStm s1 s2) = max (maxargs s1) (maxargs s2)
maxargs (AssignStm _  e )   = maxargsHelper e
maxargs (PrintStm es)       = max topCount maxSubCount
  where
    topCount    = length es
    maxSubCount = maximum (0 : map maxargsHelper es)

maxargsHelper :: Expr -> Int
maxargsHelper (EseqExpr s e) = max (maxargs s) (maxargsHelper e)
maxargsHelper _              = 0

-- ===============================
--   Modular transformer-based VM
-- ===============================

-- Effects: errors + output log + mutable table
type InterpM a = ExceptT T.Text (WriterT [T.Text] (State Table)) a

-- run with a starting table; keep IO at the edge
runInterp :: Table -> InterpM a -> (Either T.Text a, [T.Text], Table)
runInterp t m =
  let ((res, outs), t') = runState (runWriterT (runExceptT m)) t
  in (res, outs, t')

-- effect helpers
emit :: T.Text -> InterpM ()
emit t = tell [t]

lookupVar :: ID -> InterpM Int
lookupVar x = do
  tbl <- get
  case M.lookup x tbl of
    Nothing -> throwError $ "Unbound variable: " <> x
    Just n  -> pure n

assignVar :: ID -> Int -> InterpM ()
assignVar x n = modify (M.insert x n)

-- ===========
--   Semantics
-- ===========

evalStm :: Stm -> InterpM ()
evalStm (CompoundStm s1 s2) = evalStm s1 >> evalStm s2
evalStm (AssignStm x e)     = evalExp e >>= assignVar x
evalStm (PrintStm es)       = do
  vs <- traverse evalExp es
  emit (T.intercalate " " (map (T.pack . show) vs))

evalExp :: Expr -> InterpM Int
evalExp (IdExpr x)       = lookupVar x
evalExp (NumExpr n)      = pure n
evalExp (EseqExpr s e)   = evalStm s >> evalExp e
evalExp (OpExpr e1 o e2) = do
  n1 <- evalExp e1
  n2 <- evalExp e2
  case o of
    Plus  -> pure (n1 + n2)
    Minus -> pure (n1 - n2)
    Times -> pure (n1 * n2)
    Div   -> if n2 == 0
                then throwError "Division by zero"
                else pure (n1 `div` n2)

-- ==============
--   Parser
-- ==============

-- space skipping
ss :: Parser ()
ss = skipSpace

lexeme :: Parser a -> Parser a
lexeme p = p <* ss

symbol :: T.Text -> Parser T.Text
symbol = lexeme . string

-- identifiers: [A-Za-z] [A-Za-z0-9_]*, excluding reserved keywords
ident :: Parser T.Text
ident = lexeme $ do
  h  <- letter
  ts <- many' (letter <|> digit <|> char '_')
  let w = T.pack (h:ts)
  when (w == "print") (fail "reserved keyword: print")
  pure w

-- numbers
number :: Parser Int
number = lexeme (decimal :: Parser Int)

-- Statements/programs
parseFun :: T.Text -> Either String Stm
parseFun = parseOnly (ss *> parseProgram <* ss <* endOfInput)

parseProgram :: Parser Stm
parseProgram = do
  stms <- parseStm `sepBy1` symbol ";"
  pure (foldr1 CompoundStm stms)

parseStm :: Parser Stm
parseStm = parsePrint <|> parseAssign

-- look-ahead assignment: only commit if we actually see ':='
parseAssign :: Parser Stm
parseAssign = do
  x <- lookAhead (ident <* symbol ":=")
  _ <- ident
  _ <- symbol ":="
  e <- parseExpr
  pure (AssignStm x e)

parsePrint :: Parser Stm
parsePrint = do
  _  <- symbol "print"
  _  <- symbol "("
  es <- parseExpr `sepBy` symbol ","
  _  <- symbol ")"
  pure (PrintStm es)

-- Expressions with proper precedence & left associativity
-- expr   ::= add
-- add    ::= mul ((+|-) mul)*
-- mul    ::= factor ((*|/) factor)*
-- factor ::= id | num | eseq | '(' expr ')'

parseExpr :: Parser Expr
parseExpr = parseAdd

parseAdd :: Parser Expr
parseAdd = chainl1 parseMul addop
  where
    addop =  (symbol "+" >> pure (\a b -> OpExpr a Plus  b))
         <|> (symbol "-" >> pure (\a b -> OpExpr a Minus b))

parseMul :: Parser Expr
parseMul = chainl1 parseFactor mulop
  where
    mulop =  (symbol "*" >> pure (\a b -> OpExpr a Times b))
         <|> (symbol "/" >> pure (\a b -> OpExpr a Div   b))

parseFactor :: Parser Expr
parseFactor =
      parseEseq
  <|> (IdExpr  <$> ident)
  <|> (NumExpr <$> number)
  <|> (symbol "(" *> parseExpr <* symbol ")")

parseEseq :: Parser Expr
parseEseq = do
  _ <- symbol "("
  s <- parseStm
  _ <- symbol ","
  e <- parseExpr
  _ <- symbol ")"
  pure (EseqExpr s e)

-- simple left-associative chain combinator
chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = do
  x <- p
  rest x
  where
    rest x = (do
               f <- op
               y <- p
               rest (f x y))
             <|> pure x
