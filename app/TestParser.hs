module Main where

import Parser
import Core

main :: IO ()
main = do
  putStrLn "--- Testing BCT Parser ---"
  
  -- The Christmas Program
  let code = "let ignore = print \"Qual seu nome?\" in \
             \let name = readLine () in \
             \print name"
             
  case parse code of
    Left err -> putStrLn $ "FAILED: " ++ err
    Right ast -> do
      putStrLn "SUCCESS! Parsed AST:"
      print ast