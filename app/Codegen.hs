module Codegen where

import Core
import Control.Monad.State
import Control.Monad.Reader
import qualified Data.Map as Map
import Data.List (intercalate)

-- 1. THE ARCHITECTURE
-- Map names ("x") in source to LLVM operands ("%tmp1")
type Env = Map.Map String String

-- State tracks global things: unique counters, generated lines, string constants
data CodegenState = CodegenState
  { count   :: Int
  , code    :: [String]
  , strings :: Map.Map String String -- Content -> Global Name (@str0)
  }

-- The Monad Stack: Reader (Env) + State (CodegenState)
type Codegen a = ReaderT Codegen.Env (State CodegenState) a

-- Generate fresh temp. regs. name
fresh :: Codegen String
fresh = do
  s <- get
  let n = count s
  put s { count = n + 1 }
  return $ "%tmp" ++ show n

emit :: String -> Codegen ()
emit instr = do
  s <- get
  put s { code = code s ++ [instr] }

addString :: String -> Codegen String
addString str = do
  s <- get
  case Map.lookup str (strings s) of
    Just name -> return name
    Nothing -> do
      let name = "@str" ++ show (Map.size (strings s))
      put s { strings = Map.insert str name (strings s) }
      return name

-- THE COMPILER
compile :: Term -> Codegen String
compile term = case term of
  
  -- Literals
  StrLit s -> do
    name <- addString s
    let len = length s + 1
    let typeStr = "[" ++ show len ++ " x i8]"
    reg <- fresh
    emit $ reg ++ " = getelementptr inbounds " ++ typeStr ++ ", " ++ typeStr ++ "* " ++ name ++ ", i64 0, i64 0"
    return reg

  UnitLit -> return "0" -- Unit is treated as null/0

  -- Variables
  Var x -> do
    env <- ask
    case Map.lookup x env of
      Just reg -> return reg
      Nothing  -> error $ "Codegen Error: Variable '" ++ x ++ "' not in scope during generation!"

  -- Let Binding 
  Let x _ expr body -> do
    valReg <- compile expr
    -- 'local' extends the environment ONLY for 'compile body'
    local (Map.insert x valReg) (compile body)

  -- Function Application & Effects
  App (Var "print") arg -> do
    val <- compile arg
    emit $ "call void @print(i8* " ++ val ++ ")"
    return "0"

  App (Var "readLine") _ -> do
    reg <- fresh
    emit $ reg ++ " = call i8* @readLine(i8* null)"
    return reg
    
  App (App (Var "concat") arg1) arg2 -> do
    v1 <- compile arg1
    v2 <- compile arg2
    reg <- fresh
    emit $ reg ++ " = call i8* @concat(i8* " ++ v1 ++ ", i8* " ++ v2 ++ ")"
    return reg

  -- General Application (Not supported in MVP without closures)
  App f x -> error $ "General function application not supported in MVP Codegen: " ++ show (App f x)

  _ -> error $ "Codegen not implemented for: " ++ show term

-- Driver function
codegenProgram :: Term -> String
codegenProgram ast = 
  let initialState = CodegenState 0 [] Map.empty
      -- Run ReaderT with empty Env, then run State
      (_, finalState) = runState (runReaderT (compile ast) Map.empty) initialState
      
      globalStrings = unlines $ map defineString (Map.toList (strings finalState))
      body = unlines (map ("  " ++) (code finalState))
      
  in unlines
     [ "; ModuleID = 'BCT'"
     , "declare void @print(i8*)"
     , "declare i8* @readLine(i8*)"
     , "declare i8* @concat(i8*, i8*)"
     , ""
     , globalStrings
     , "define i32 @main() {"
     , body
     , "  ret i32 0"
     , "}"
     ]

  where
    defineString (content, name) =
      let len = length content + 1
      in name ++ " = private unnamed_addr constant [" ++ show len ++ " x i8] c\"" ++ content ++ "\\00\""