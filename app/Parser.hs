module Parser where

import Lexer
import Core

type Parser a = [Token] -> Either String (a, [Token])

-- Entry point
parse :: String -> Either String Term
parse code = case parseTerm (lexString code) of
  Right (term, []) -> Right term
  Right (_, rest)  -> Left $ "Parser Error: Unused tokens left: " ++ show rest
  Left err         -> Left err

-- 1. Terms (Let, Lambda)
parseTerm :: Parser Term
parseTerm (TLet : rest) = parseLet rest
parseTerm (TLambda : rest) = parseLam rest
parseTerm tokens = parseApp tokens

-- 2. Let Binding: let x = e1 in e2
parseLet :: Parser Term
parseLet tokens = do
  (name, t1) <- parseIdent tokens
  (_, t2)    <- expect TEqual t1
  (val, t3)  <- parseTerm t2
  (_, t4)    <- expect TIn t3
  (body, t5) <- parseTerm t4
  -- MVP: We default the type of 'x' to Universe 0 (Type) since we don't have annotations yet
  return (Let name (Universe 0) val body, t5)

-- 3. Lambda: \x . e  (or \x -> e)
parseLam :: Parser Term
parseLam tokens = do
  (name, t1) <- parseIdent tokens
  (_, t2)    <- expectArrowOrDot t1
  (body, t3) <- parseTerm t2
  return (Lam name body, t3)

-- 4. Application: f x y
parseApp :: Parser Term
parseApp tokens = do
  (atom, rest) <- parseAtom tokens
  loop atom rest
  where
    loop acc ts = case parseAtom ts of
      Right (next, rest') -> loop (App acc next) rest'
      Left _              -> Right (acc, ts)

-- 5. Atomic expressions (Vars, Literals, Parens)
parseAtom :: Parser Term
parseAtom (TIdent x : rest) = Right (Var x, rest)
parseAtom (TStr s : rest)   = Right (StrLit s, rest)
parseAtom (TLParen : TRParen : rest) = Right (UnitLit, rest) -- Parse () as Unit
parseAtom (TLParen : rest) = do
  (e, t1) <- parseTerm rest
  (_, t2) <- expect TRParen t1
  return (e, t2)
parseAtom _ = Left "Expected expression (variable, literal, or parens)"

-- Helpers
parseIdent :: Parser String
parseIdent (TIdent x : rest) = Right (x, rest)
parseIdent _ = Left "Expected identifier"

expect :: Token -> Parser ()
expect t (x:xs) | x == t = Right ((), xs)
expect t got = Left $ "Expected " ++ show t ++ " but got " ++ show (take 1 got)

expectArrowOrDot :: Parser ()
expectArrowOrDot (TDot : rest)   = Right ((), rest)
expectArrowOrDot (TArrow : rest) = Right ((), rest)
expectArrowOrDot got = Left $ "Expected . or -> but got " ++ show (take 1 got)