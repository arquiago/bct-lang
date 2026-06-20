module Test where

import Core

test :: String -> Term -> IO ()
test name term = do
  putStrLn $ "--- Test: " ++ name ++ " ---"
  putStrLn $ "Input:  " ++ show term
  -- We start with an empty environment [] and name counter 0
  let val = eval [] term
  let norm = quote 0 val
  putStrLn $ "Result: " ++ show norm
  putStrLn ""

main :: IO ()
main = do
  -- Test 1: Identity Function ( (\x -> x) "Merry Christmas" )
  -- Should reduce to just "Merry Christmas"
  test "Identity Application" $
    App (Lam "x" (Var "x")) (StrLit "Merry Christmas")

  -- Test 2: Let Binding
  -- let x = "BCT" in x
  test "Let Binding" $
    Let "x" StrType (StrLit "BCT") (Var "x")

  -- Test 3: Partial Evaluation (The "Stuck" Test)
  -- (\y -> y) x  <-- 'x' is free, so it cannot compute.
  -- Should return: x0 (the normalized name for the free var)
  test "Neutral/Stuck Term" $
    App (Lam "y" (Var "y")) (Var "free_var")

  -- Test 4: Nested Functions
  -- (\x -> \y -> x) "First" "Second"
  -- Should reduce to "First" (Church Boolean True behavior)
  test "Const Function" $
    App (App (Lam "x" (Lam "y" (Var "x"))) (StrLit "First")) (StrLit "Second")