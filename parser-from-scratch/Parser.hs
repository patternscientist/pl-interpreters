
-- Parser type and proof it's Monad and Alternative
-- Author: DDPJR @patternscientist

newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

instance Functor Parser where
    fmap f (Parser px) = Parser $ \s -> do
        (x, s') <- px s
        return (f x, s')

instance Applicative Parser where
    pure x    = Parser $ \s -> Just (x, s)
    (Parser pf) <*> (Parser px) = Parser $ \s -> do
        (f, s')  <- pf s
        (x, s'') <- px s'
        return (f x, s'')
        
instance Monad Parser where 
    Parser px >>= f = Parser $ \s -> do
        (x, s') <- px s
        runParser (f x) s'
        
instance MonadFail Parser where 
    fail _ = Parser $ \_ -> Nothing

class (Applicative f) => Alternative f where 
    empty :: f a
    (<|>) :: f a -> f a -> f a
    some  :: f a -> f [a]
    some v = some_v
        where many_v = some_v <|> pure []
              some_v = (:) <$> v <*> many_v
    many :: f a -> f [a]
    many v = many_v
        where many_v = some_v <|> pure []
              some_v = (:) <$> v <*> many_v

instance Alternative Parser where
    empty = fail "" 
    (Parser px) <|> (Parser py) = Parser $ \s ->
        case px s of 
            Just (x, s') -> Just (x, s')
            Nothing      -> py s 

char :: Char -> Parser Char
char c = Parser $ \s -> 
    case s of 
        []   -> Nothing
        x:xs -> if c == x then Just (c, xs) else Nothing

str :: String -> Parser String
str = mapM char

space :: Parser Char
space = char ' ' <|> char '\n' <|> char '\r'
    <|> char '\t'

spaces :: Parser String
spaces = many space

intParser :: Parser Int
intParser = fmap str2Int $ some digitCharParser

digitCharParser :: Parser Char
digitCharParser = char '0' <|> char '1' <|> char '2'
    <|> char '3' <|> char '4' <|> char '5'
    <|> char '6' <|> char '7' <|> char '8'
    <|> char '9'

str2Int :: String -> Int 
str2Int = foldl (\acc c -> 10*acc + char2Digit c) 0 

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
char2Digit  _   = error "char2Digit: input char is not a digit"



