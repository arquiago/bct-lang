module TypeCheck where

import Core
import Control.Monad (unless, when)

-- Context tracks the TYPES of variables, not values.

type Context = [(Name, Val)]

data TypeError
  = Mismatch String String -- Expected, Actual
  | NotAFunction String
  | NotInScope Name
  deriving (Show)

-- 1. UNIFICATION (The Judge)
-- Checks if v1 === v2. Throws an error if not.
unify :: Int -> Val -> Val -> IO ()
unify k v1 v2 = case (v1, v2) of
  (VUniverse i, VUniverse j) | i == j -> return ()
  
  -- Structural equality for Neutrals (stuck terms)
  (VNeut n1, VNeut n2) -> unifyNeut k n1 n2
  
  -- Pi Types: Check domain, then check body with a fresh variable
  (VPi _ a1 f1, VPi _ a2 f2) -> do
    unify k a1 a2
    let fresh = VNeut (NVar (freshName k))
    unify (k+1) (f1 fresh) (f2 fresh)

  -- Literals
  (VUnitType, VUnitType) -> return ()
  (VStrType, VStrType)   -> return ()
  (VStrLit s1, VStrLit s2) | s1 == s2 -> return ()
  
  -- Catch-all for mismatches
  _ -> fail $ "Type Mismatch: \nExpected: " ++ show (quote k v1) ++ 
              "\nActual:   " ++ show (quote k v2)

unifyNeut :: Int -> Neutral -> Neutral -> IO ()
unifyNeut k n1 n2 = case (n1, n2) of
  (NVar x, NVar y) | x == y -> return ()
  (NApp f1 a1, NApp f2 a2) -> do
    unifyNeut k f1 f2
    unify k a1 a2
  _ -> fail $ "Neutral Mismatch: " ++ show n1 ++ " vs " ++ show n2

-- 2. INFERENCE (Create a type from a term)
infer :: Context -> Env -> Term -> IO Val
infer ctx env term = case term of
  Var x -> case lookup x ctx of
    Just t  -> return t
    Nothing -> fail $ "Variable not in scope: " ++ x

  Universe k -> return (VUniverse (k+1))
  
  -- Checking a function call (f x)
  App f x -> do
    funTy <- infer ctx env f
    case funTy of
      VPi _ argType resultFunc -> do
        check ctx env x argType
        let xVal = eval env x
        return (resultFunc xVal) -- Dependent result! Type depends on Value.
      _ -> fail $ "Trying to apply non-function: " ++ show term

  -- Function types (x:A) -> B
  Pi x a b -> do
    check ctx env a (VUniverse 0) -- Assumes Type0 for simplicity
    let aVal = eval env a
    -- Extend context with (x : aVal)
    let fresh = VNeut (NVar x) -- Shadowing for simplicity in MVP
    infer ((x, aVal):ctx) ((x, fresh):env) b
    return (VUniverse 0)
    
  -- Literals
  StrLit _ -> return VStrType
  StrType  -> return (VUniverse 0)
  UnitLit  -> return VUnitType
  UnitType -> return (VUniverse 0)

  -- Let inference
  Let x _ val body -> do
    valType <- infer ctx env val
    let valValue = eval env val
    -- Extend context: x has type valType
    -- Extend env: x has value valValue
    infer ((x, valType):ctx) ((x, valValue):env) body
  
  -- If we can't infer, we crash (or ask for annotation)
  _ -> fail $ "Cannot infer type for: " ++ show term ++ ". You can try providing a type annotation"

-- 3. CHECKING (Verify a term against a known type)
check :: Context -> Env -> Term -> Val -> IO ()
check ctx env term expectedTy = case (term, expectedTy) of
  -- Lambda checking: \x. e matches (x:A) -> B
  (Lam x body, VPi _ argType resultFunc) -> do
    let fresh = VNeut (NVar x)
    -- Check body with extended context
    check ((x, argType):ctx) ((x, fresh):env) body (resultFunc fresh)
  
  -- Fallback: Switch to Inference Mode
  _ -> do
    actualTy <- infer ctx env term
    unify 0 expectedTy actualTy