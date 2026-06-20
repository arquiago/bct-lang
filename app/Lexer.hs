module Lexer where

import Data.Char (isSpace, isAlpha, isAlphaNum)

data Token
  = TLet | TIn 
  | TColon | TEqual | TArrow      -- : = ->
  | TLambda | TDot                -- \ .
  | TLParen | TRParen             -- ( )
  | TIdent String                 -- main, print, x
  | TStr String                   -- "Hello"
  | TOp String                    -- ^ (concatenation)
  deriving (Show, Eq)

lexString :: String -> [Token]
lexString [] = []
lexString (c:cs)
  | isSpace c = lexString cs
  | c == '('  = TLParen : lexString cs
  | c == ')'  = TRParen : lexString cs
  | c == ':'  = TColon  : lexString cs
  | c == '\\' = TLambda : lexString cs
  | c == '.'  = TDot    : lexString cs
  | c == '='  = TEqual  : lexString cs
  | c == '"'  = lexStrLiteral "" cs
  | c == '-' && (not (null cs) && head cs == '>') = TArrow : lexString (tail cs)
  | c == '^'  = TOp "^" : lexString cs
  | isAlpha c = lexIdent [c] cs
  | isAlpha c || c == '_' = lexIdent [c] cs
  | otherwise = error $ "Lexer Error: Unknown character " ++ [c]

  

-- Parse String Literal (accumulates until next quote)
lexStrLiteral :: String -> String -> [Token]
lexStrLiteral _ [] = error "Lexer Error: Unclosed string literal"
lexStrLiteral acc (c:cs)
  | c == '"'  = TStr (reverse acc) : lexString cs
  | otherwise = lexStrLiteral (c:acc) cs

-- Parse Identifier or Keyword
lexIdent :: String -> String -> [Token]
lexIdent acc [] = [checkKeyword (reverse acc)]
lexIdent acc (c:cs)
  | isAlphaNum c || c == '_' || c == '\'' = lexIdent (c:acc) cs
  | otherwise = checkKeyword (reverse acc) : lexString (c:cs)

checkKeyword :: String -> Token
checkKeyword "let" = TLet
checkKeyword "in"  = TIn
checkKeyword s     = TIdent s