module Main where

import Core
import TypeCheck
import Control.Monad (void)
import Control.Exception (catch, IOException)

-- Helper to run a test and print Pass/Fail
runTest :: String -> IO () -> IO ()
runTest name action = do
  putStr $ "Test: " ++ name ++ " ... "
  result <- try action
  case result of
    Left err -> putStrLn $ "FAILED\n  " ++ err
    Right () -> putStrLn "PASSED"

-- Simple error catching for the test harness
try :: IO a -> IO (Either String a)
try action = catch (Right <$> action) handler
  where handler :: IOError -> IO (Either String a)
        handler e = return (Left (show e))
        -- Note: In a real app we'd use safe-exceptions, 
        -- but for this MVP script, we'll rely on the IO fail in TypeCheck.hs

main :: IO ()
main = do
  putStrLn "--- Type Checker Verification ---"

  -- TEST 1: Literal Inference
  -- Does "Hello" infer to StrType?
  runTest "Infer String Literal" $ do
    t <- infer [] [] (StrLit "Hello")
    unify 0 t VStrType

  -- TEST 2: Lambda Checking
  -- Does (\x -> x) match the type (Str -> Str)?
  runTest "Check Identity Lambda (Str -> Str)" $ do
    let idFunc = Lam "x" (Var "x")
    let strToStr = VPi "x" VStrType (\_ -> VStrType)
    check [] [] idFunc strToStr

  -- TEST 3: Application Inference
  -- Given a context where f : (Str -> Unit), does (f "Merry Xmas") infer to Unit?
  runTest "Infer Application (f x)" $ do
    -- We must mock a context where 'f' exists because we can't infer a bare lambda
    let strToUnit = VPi "x" VStrType (\_ -> VUnitType)
    let ctx = [("f", strToUnit)]
    
    -- We assume 'f' is a Neutral variable in the environment for this test
    let env = [("f", VNeut (NVar "f"))]
    
    t <- infer ctx env (App (Var "f") (StrLit "Merry Xmas"))
    unify 0 t VUnitType

  -- TEST 4: Dependent Application
  -- The Holy Grail. 
  -- Given vec : (n: Nat) -> Type
  -- Does (vec 10) return a Type?
  runTest "Infer Dependent App (vec 10)" $ do
    -- Let's pretend StrType is Nat for this test (since we don't have Nat yet)
    -- Type: (n : Str) -> Type
    let depType = VPi "n" VStrType (\_ -> VUniverse 0)
    let ctx = [("vec", depType)]
    let env = [("vec", VNeut (NVar "vec"))]
    
    t <- infer ctx env (App (Var "vec") (StrLit "10"))
    unify 0 t (VUniverse 0)

  -- TEST 5: The Guard Rail
  -- This MUST fail. Checking "Hello" against UnitType.
  putStr "Test: Reject Invalid Type ... "
  result <- try $ check [] [] (StrLit "Hello") VUnitType
  case result of
    Left _ -> putStrLn "PASSED (Correctly Rejected)"
    Right _ -> putStrLn "FAILED (Accepted invalid type!)"