{-# LANGUAGE OverloadedStrings #-}
module Lib where

-- Straight-Line Program Interpreter (ported over from SML)
-- Author: DDPJR @patternscientist

import Control.Monad.State
import Control.Applicative 
import qualified Data.Text as T
import qualified Data.Map.Strict as M
import Data.Attoparsec.Text hiding (take)
import Data.Attoparsec.Combinator (lookAhead)

type ID = T.Text

type Table = M.Map ID Int

type Env = State Table

data Binop = Plus | Minus | Times | Div
    deriving (Show, Eq)

data Stm = CompoundStm Stm Stm
         | AssignStm ID Expr
         | PrintStm [Expr]
    deriving (Show, Eq)

data Expr = IdExpr ID
         | NumExpr Int
         | OpExpr Expr Binop Expr
         | EseqExpr Stm Expr
    deriving (Show, Eq)


maxargs :: Stm -> Int 
-- REQUIRES: True 
-- ENSURES: `maxargs s` evaluates to the maximum number of arguments of 
-- any print statement within any substatement or subexpression of 
-- the given statement `s`.
maxargs (CompoundStm s1 s2)     = max (maxargs s1) (maxargs s2)
maxargs (AssignStm _ e)         = maxargsHelper e
maxargs (PrintStm es)           = max topCount maxSubCount
    where topCount    = length es
          maxSubCount = maximum (0 : map maxargsHelper es)

maxargsHelper :: Expr -> Int 
-- REQUIRES: True
-- ENSURES: `maxargsHelper e` evaluates to the maximum number of arguments
-- of any print statement within any substatement or subexpression of 
-- the given expression `e`.
maxargsHelper (EseqExpr s e) = max (maxargsHelper e) (maxargs s)
maxargsHelper _             = 0 

interp :: Stm -> IO (Env ())
-- REQUIRES: True 
-- ENSURES: `interp s` interprets statement `s` in the context of an empty table by
-- producing the approriate side-effect(s) (i.e. printing and/or modifying table state).
interp s = interpStm s M.empty

interpStm :: Stm -> Table -> IO (Env ()) 
-- REQUIRES: True
-- ENSURES: `interpStm s t` interprets statement `s` in the context of table `t` by
-- producing the approriate side-effect(s) (i.e. printing and/or modifying table state).
interpStm (CompoundStm s1 s2)  tbl = do
    env  <- interpStm s1 tbl
    let tbl' = execState env tbl
    interpStm s2 tbl'
interpStm (AssignStm i e)      tbl = do
    env <- interpExpr e tbl
    return . state $ \_ ->
        case evalState env tbl of
            Nothing -> error $ "The expression assigned identifier " ++ T.unpack i ++ " yields Nothing"
            Just n  -> ((), M.insert i n tbl) 
interpStm (PrintStm [])        tbl = return . put $ tbl
interpStm (PrintStm (e:es))    tbl = do
    env <- interpExpr e tbl
    let (eMaybe, tbl') = runState env tbl
    case eMaybe of 
        Nothing -> putStrLn "Nothing"
        Just n  -> print n
    interpStm (PrintStm es) tbl'

interpExpr :: Expr -> Table -> IO (Env (Maybe Int))
-- REQUIRES: True
-- ENSURES: `interpExpr e t` interprets expression `e` in the context of table `t`,
-- possibly producing certain side-effect(s) (i.e. printing and/or modifying table state)
-- in the process.
interpExpr (IdExpr i)     tbl = do
    return . state $ \_ -> (M.lookup i tbl, tbl) 
interpExpr (NumExpr n)    tbl = do
    return . state $ \_ -> (Just n, tbl)
interpExpr (EseqExpr s e) tbl = do
    env <- interpStm s tbl
    let tbl' = execState env tbl
    interpExpr e tbl'
interpExpr (OpExpr e1 op e2) tbl = do
    env  <- interpExpr e1 tbl
    let (e1Maybe, tbl') = runState env tbl
    case e1Maybe of 
        Nothing -> return . state $ \_ -> (Nothing, tbl')
        Just n1 -> do { 
            env' <- interpExpr e2 tbl'
          ; let (e2Maybe, tbl'') = runState env' tbl'
          ; case e2Maybe of  
                Nothing -> return . state $ \_ -> (Nothing, tbl'')
                Just n2 -> case op of 
                            Plus  -> return . state $ \_ -> (Just (n1+n2), tbl'') 
                            Minus -> return . state $ \_ -> (Just (n1-n2), tbl'') 
                            Times -> return . state $ \_ -> (Just (n1*n2), tbl'')
                            Div   -> let result = if n2 == 0 then Nothing else Just (n1 `div` n2)
                                     in return . state $ \_ -> (result, tbl'')
        } 

ss :: Parser ()
ss = skipSpace 

word :: Parser T.Text
word = T.pack <$> many1 letter

parseFun :: T.Text -> Either String Stm
parseFun = parseOnly parseProgram

parseProgram :: Parser Stm
parseProgram = do
    stms <- parseProgramHelper
    return $ foldr1 (\s acc -> CompoundStm s acc) stms

parseProgramHelper :: Parser [Stm]
parseProgramHelper = do
    s      <- parseStm <* ss
    maybeC <- peekChar
    case maybeC of
        Nothing -> return [s] 
        _       -> (s:) <$> (";" *> ss *> parseProgramHelper)

parseStm :: Parser Stm
parseStm = parsePrint 
        <|> parseAssign

parseAssign :: Parser Stm
parseAssign = do
    -- *peek* to be sure we're looking at "ID :="
    i <- lookAhead (word <* ss <* ":=")
    _ <- word *> ss -- now we know the parse will succeed (and already have it's output)
    ":=" *> ss
    e <- parseExpr
    return $ AssignStm i e

parsePrint :: Parser Stm
parsePrint = do
    "print" *> ss
    "("     *> ss
    es <- parsePrintHelper <* ss
    ")"     *> ss
    return $ PrintStm es 

parsePrintHelper :: Parser [Expr]
parsePrintHelper = do
    c <- peekChar'
    if c == ')'
    then return []
    else do {
        e  <- parseExpr <*  ss
    ;  ("," <|> "")     *> ss
    ;  (e:) <$> parsePrintHelper  
    } 

-- term ::= id | num | eseq | '(' expr ')'
parseTerm :: Parser Expr 
parseTerm =  parseEseq <* ss 
         <|> parseID   <* ss
         <|> parseNum  <* ss
         <|> "(" *> ss *> parseExpr <* ")" <* ss

-- expr ::= term (binop term)*
parseExpr :: Parser Expr
parseExpr = do
    first <- parseTerm <* ss
    rest  <- many' $ do {
                op <- parseBinop <* ss
              ; t  <- parseTerm  <* ss
              ; return (op, t)
            }
    -- left-associate: (((first `op1` t1) `op2` t2)...)
    return $ foldl (\acc (op,t) -> OpExpr acc op t) first rest

parseID :: Parser Expr
parseID = IdExpr <$> word

parseNum :: Parser Expr
parseNum = NumExpr <$> str2Int <$> many1 digit 

parseBinop :: Parser Binop
parseBinop =  "+" *> return Plus
          <|> "-" *> return Minus
          <|> "*" *> return Times
          <|> "/" *> return Div

parseEseq :: Parser Expr
parseEseq = do
    "(" *> ss
    s <- parseStm  <* ss
    "," *> ss
    e <- parseExpr <* ss
    ")" *> ss
    return $ EseqExpr s e

parseOp :: Parser Expr
parseOp = 
    liftA3 
        (\e1 op e2 -> OpExpr e1 op e2) 
        (parseExpr <* ss)
        (parseBinop <* ss)
        (parseExpr <* ss)

str2Int :: String -> Int
str2Int = foldl (\acc x -> 10 * acc + char2Digit x) 0

char2Digit :: Char -> Int
char2Digit '0' = 0
char2Digit '1' = 1
char2Digit '2' = 2
char2Digit '3' = 3
char2Digit '4' = 4
char2Digit '5' = 5
char2Digit '6' = 6
char2Digit '7' = 7
char2Digit '8' = 8
char2Digit '9' = 9
char2Digit  _  = error "char2Digit: input char is not a digit"


















