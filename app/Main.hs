module Main where

import System.Environment (getArgs)
import System.Process (callProcess)
import System.FilePath (replaceExtension)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Core
import Lexer
import Parser
import TypeCheck
import Codegen

-- 1. SETUP THE STANDARD LIBRARY TYPES
-- We need to tell the Type Checker that 'print' is (String -> Unit), etc.
initialContext :: Context
initialContext = 
  [ ("print",    printType)
  , ("readLine", readLineType)
  , ("concat",   concatType)
  ]
  where
    -- print : String -> Unit
    printType = VPi "s" VStrType (\_ -> VUnitType)
    
    -- readLine : Unit -> String
    readLineType = VPi "u" VUnitType (\_ -> VStrType)
    
    -- concat : String -> String -> String
    concatType = VPi "s1" VStrType (\_ -> 
                   VPi "s2" VStrType (\_ -> VStrType))

-- Fake environment for evaluation (variables are just Neutrals/Stuck)
initialEnv :: Core.Env
initialEnv = 
  [ ("print",    VNeut (NVar "print"))
  , ("readLine", VNeut (NVar "readLine"))
  , ("concat",   VNeut (NVar "concat"))
  ]

-- 2. THE COMPILER PIPELINE
main :: IO ()
main = do
  args <- getArgs
  case args of
    [fileName] -> compileFile fileName
    _ -> do
      hPutStrLn stderr "Usage: bct <file.bct>"
      exitFailure

compileFile :: FilePath -> IO ()
compileFile path = do
  putStrLn $ "[*] Compiling " ++ path ++ "..."
  
  -- 1. Read Source
  source <- readFile path
  
  -- 2. Parse
  ast <- case parse source of
    Left err -> die $ "[!] Parse Error: " ++ err
    Right t  -> return t
  
  putStrLn "[*] Parsed successfully."
  
  -- 3. Type Check (Infer type of main program)
  -- We assume the program is a sequence of Let/App that returns Unit or String
  _ <- infer initialContext initialEnv ast
  putStrLn "[*] Type Check passed."

  -- 4. Codegen (LLVM IR)
  let llvmCode = codegenProgram ast
  let llPath = replaceExtension path ".ll"
  writeFile llPath llvmCode
  putStrLn $ "[*] Generated LLVM IR: " ++ llPath

  -- 5. Native Compilation (Call Clang)
  -- We link against runtm.c
  let binPath = replaceExtension path "" -- Remove extension for binary
  putStrLn "[*] Linking with Runtime..."
  callProcess "clang" ["rts/rts.c", llPath, "-o", binPath]
  
  putStrLn $ "[SUCCESS] Binary created: ./" ++ binPath
  putStrLn $ "Not without the help of our ladies: Yves, ARTMS, Twice, NMIXX, Girls' Generation and More!"

die :: String -> IO a
die msg = do
  hPutStrLn stderr msg
  exitFailure