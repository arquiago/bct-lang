module Core where

type Name = String

-- 1. SYNTAX: What the parser produces
data Term
  = Var Name
  | Universe Int        -- Type 0, Type 1...
  | Pi Name Term Term   -- (x : A) -> B
  | Lam Name Term       -- \x -> e
  | App Term Term       -- f x
  | Let Name Term Term Term
  -- Primitives
  | UnitType            -- Unit
  | UnitLit             -- ()
  | StrType             -- String
  | StrLit String       -- "Feliz natal"
  | IOType Term         -- IO a
  deriving (Show, Eq)

-- 2. SEMANTICS: What the type checker handles
-- HOAS style
data Val
  = VUniverse Int
  | VPi Name Val (Val -> Val)  
  | VLam Name (Val -> Val)
  | VNeut Neutral              -- Irreducible term
  | VUnitType
  | VUnitLit
  | VStrType
  | VStrLit String
  | VIOType Val

-- stuck terms
data Neutral
  = NVar Name
  | NApp Neutral Val
  

instance Show Val where
  show v = show (quote 0 v)

instance Show Neutral where
  show n = show (quoteNeut 0 n)

-- Environment: names -> values
type Env = [(Name, Val)]

eval :: Env -> Term -> Val
eval env t = case t of
  Var x -> 
    case lookup x env of
      Just v  -> v
      Nothing -> VNeut (NVar x) -- free variable

  Universe k -> VUniverse k
  
  -- Pi and Lam returns closures
  Pi x a b -> 
    VPi x (eval env a) (\v -> eval ((x,v) : env) b)
    
  Lam x e -> 
    VLam x (\v -> eval ((x,v) : env) e)

  App f x -> 
    let vf = eval env f
        vx = eval env x
    in apply vf vx

  Let x _ e body -> 
    let ve = eval env e
    in eval ((x, ve) : env) body

  -- base types
  UnitType -> VUnitType
  UnitLit  -> VUnitLit
  StrType  -> VStrType
  StrLit s -> VStrLit s
  IOType a -> VIOType (eval env a)

apply :: Val -> Val -> Val
apply (VLam _ f) v = f v            -- Reduce: (\x. e) v  ==>  e[x/v]
apply (VNeut n)  v = VNeut (NApp n v) -- Stuck: x v      ==>  x v
apply _ _ = error "Runtime Error: Tying to apply a non-function during type checking!"

-- Value to Term conversion
quote :: Int -> Val -> Term
quote k v = case v of
  VUniverse i -> Universe i
  
  -- generate a fresh var (Quote k), apply f to it, then recurse
  VPi x a f -> 
    Pi x (quote k a) (quote (k+1) (f (VNeut (NVar (freshName k)))))
    
  VLam x f -> 
    Lam x (quote (k+1) (f (VNeut (NVar (freshName k)))))
    
  VNeut n -> quoteNeut k n
  
  VUnitType -> UnitType
  VUnitLit  -> UnitLit
  VStrType  -> StrType
  VStrLit s -> StrLit s
  VIOType a -> IOType (quote k a)

-- Quote neutral terms (stuck variables)
quoteNeut :: Int -> Neutral -> Term
quoteNeut k n = case n of
  NVar x   -> Var x
  NApp nn v -> App (quoteNeut k nn) (quote k v)

-- Helper to make unique variable names for printing (x0, x1, x2...)
freshName :: Int -> String
freshName k = "x" ++ show k