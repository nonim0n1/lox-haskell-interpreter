import System.IO  
import Data.List

data TokenType =   
-- Single-character tokens.
    LEFT_PAREN  
  | RIGHT_PAREN
  | LEFT_BRACE 
  | RIGHT_BRACE
  | COMMA
  | DOT
  | MINUS
  | PLUS
  | SEMICOLON
  | SLASH
  | STAR

-- One or two character tokens.
  | BANG
  | BANG_EQUAL
  | EQUAL
  | EQUAL_EQUAL
  | GREATER
  | GREATER_EQUAL
  | LESS
  | LESS_EQUAL

-- Literals.
  | IDENTIFIER
  | STRING
  | NUMBER

-- Keywords.
  | AND
  | CLASS
  | ELSE
  | FALSE
  | FUN
  | FOR
  | IF
  | NIL
  | OR
  | PRINT
  | RETURN
  | SUPER
  | THIS
  | TRUE
  | VAR
  | WHILE

  | EOF
-- Токены - Заглушки, обработка ошибок и комментариев будет позже
  | TempTokenERROR
  | TempTokenCOMMENT
  deriving (Show) 


testToken = Token {tokenType=NUMBER , lexeme="2", literal='w', line=123}

data Token = Token {
  tokenType :: TokenType
, lexeme :: String 
, literal :: Char  
, line :: Int 
  } deriving (Show)

-- tokenInfo :: Token -> String
--tokenInfo t = 
--  " type: " ++ (show (tokenType (t))) ++  
--  " lexeme: " ++ lexeme t ++ 
--  " literal: " ++ literal t 

setTokenType lexeme
 | lexeme == '(' = LEFT_PAREN 
 | lexeme == ')' = RIGHT_PAREN 
 | lexeme == '{' = LEFT_BRACE 
 | lexeme == '}' = RIGHT_BRACE 
 | lexeme == ',' = COMMA 
 | lexeme == '.' = DOT 
 | lexeme == '-' = MINUS 
 | lexeme == '+' = PLUS 
 | lexeme == ';' = SEMICOLON
 | lexeme == '*' = STAR
 | lexeme == '!' = BANG 
-- | lexeme == '!=" = BANG_EQUAL
 | lexeme == '=' = EQUAL
-- | lexeme == '==" = EQUAL_EQUAL
 | lexeme == '<' = LESS
-- | lexeme == '<=' = LESS_EQUAL
 | lexeme == '>' = GREATER
-- | lexeme == '>=" = GREATER_EQUAL
 | lexeme == '/' = SLASH
-- | lexeme == '//" = TempTokenCOMMENT 
 | otherwise = TempTokenERROR
setTokenLiteral x = x 
setTokenLine x = x 

--loxCode = 'SUPER "stringstring" simple + Lox COde -  with (blabla)'

-- lexemaList = words loxCode


tokensStringList = (show (Token {tokenType=EOF, lexeme="", literal=' ', line=0}))


starNum = 0
currentCharNum = 0
currentlineNum = 1

mainTokenList :: [Token]
mainTokenList = []

main = do  
    handle <- openFile "somecode.lox" ReadMode
    
    readLoop handle currentCharNum currentlineNum mainTokenList 
    hClose handle



readLoop handle charNum lineNum tokenList = do 
  isEnd <- hIsEOF handle
  if isEnd 
    then do
      putStrLn $ show tokenList
      return ()
    else do 
      currentChar <- hGetChar handle
      let someToken = Token {tokenType=(setTokenType currentChar) , lexeme=[currentChar], literal=currentChar, line=lineNum}
      putStrLn $ show someToken
      readLoop handle (charNum + 1) (lineNum + 1) (tokenList ++ (singleton someToken))
-- check all test stuff and delete 
