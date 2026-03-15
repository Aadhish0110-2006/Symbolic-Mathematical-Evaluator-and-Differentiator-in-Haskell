-- Define the Algebraic Data Type for Mathematical Expressions
data Expr = Num Double
          | Var String
          | Add Expr Expr
          | Mul Expr Expr
          deriving (Eq, Show)

-- 1. EVALUATOR
-- Evaluates the expression given an environment (variable bindings)
eval :: [(String, Double)] -> Expr -> Double
eval _   (Num n)     = n
eval env (Var x)     = case lookup x env of
                         Just val -> val
                         Nothing  -> error $ "Variable " ++ x ++ " not found."
eval env (Add e1 e2) = eval env e1 + eval env e2
eval env (Mul e1 e2) = eval env e1 * eval env e2

-- 2. DIFFERENTIATOR
-- Symbolically differentiates an expression with respect to a variable
diff :: String -> Expr -> Expr
diff _ (Num _) = Num 0.0
diff x (Var y) 
    | x == y    = Num 1.0
    | otherwise = Num 0.0
diff x (Add e1 e2) = Add (diff x e1) (diff x e2)
diff x (Mul e1 e2) = Add (Mul (diff x e1) e2) (Mul e1 (diff x e2)) -- Product Rule

-- 3. SIMPLIFIER
-- Cleans up the resulting expression trees (e.g., removing + 0 or * 1)
simplify :: Expr -> Expr
simplify (Add (Num 0.0) e) = simplify e
simplify (Add e (Num 0.0)) = simplify e
simplify (Add (Num n) (Num m)) = Num (n + m)
simplify (Mul (Num 0.0) _) = Num 0.0
simplify (Mul _ (Num 0.0)) = Num 0.0
simplify (Mul (Num 1.0) e) = simplify e
simplify (Mul e (Num 1.0)) = simplify e
simplify (Mul (Num n) (Num m)) = Num (n * m)
simplify (Add e1 e2) = Add (simplify e1) (simplify e2)
simplify (Mul e1 e2) = Mul (simplify e1) (simplify e2)
simplify e = e