type Environment = [(String, Expr)]
data Expr = Var String | Lam String Expr | App Expr Expr | Closure String Expr Environment | Zero | Succ Expr deriving (Eq, Show, Read)
data Frame = AppFrame Expr | LamFrame String Expr deriving (Eq, Show, Read)
type Continuation = [Frame]
type Configuration = (Expr, Environment, Continuation)

lookup' :: String -> Environment -> Maybe Expr
lookup' _ [] = Nothing
lookup' var ((name, expr) : env) | var == name = Just expr
                                 | otherwise = lookup' var env

eval1 :: Configuration -> Configuration
-- Rule 1
-- R1: x       | E1 | K ⟼ λx -> e | E2 | K where lookup x in E1 is cl(λx -> e, E2)
eval1 (Var x, env, k) = case lookup' x env of
  Just x -> (x, env, k)
  _ -> error "Variable not bound in environment"

-- Rule 2
-- R2: e1 e2   | E | K ⟼ e1 | E | [-] e2 E :: K
eval1 (App e1 e2, env, k) = (e1, env, AppFrame e2 : k)

-- Rule 3
-- R3: λx -> e | E | K ⟼ cl(λx -> e, E) | E | K
eval1 (Lam x e, env, k) = (Closure x e env, env, k)

-- Rule 4
-- R4: W       | E1 | [-] e E2 :: K ⟼ e | E2 | W [-] :: K
eval1 (Closure var expr env, configEnv, k) = case head k of
                                                AppFrame exprApp -> (exprApp, env, LamFrame var expr : tail k)
                                                LamFrame str exprLam -> (exprLam, (str, Closure var expr env) : env, tail k)

evalLoop :: Configuration -> IO ()
evalLoop config = do
    putStrLn $ "Current Configuration: " ++ show config
    putStrLn "-----------------------------------------------------------------------------------"
    if isTerminated config
        then terminate config 
    else evalLoop (eval1 config)

-- Helper function to check if evaluation is terminated
isTerminated :: Configuration -> Bool
isTerminated (App _ _, _, _) = False
isTerminated (Var _, _, []) = False
isTerminated (_, _, []) = True
isTerminated (_, _, _) = False

example :: Expr
example = App (Lam "v"
                (App (App (Var "v") (Lam "z" (Var "z")))
                      (App (Lam "v" (App (App (Var "v") (Lam "x" (Lam "y" (Var "x")))) (Lam "z" (Var "z"))))
                          (Lam "x" (Lam "y" (Var "x"))))))
              (Lam "x" (Lam "y" (Var "y")))
-- example = App (Lam "x" (Var "x")) (Lam "y" (Var "y"))
-- example = App (Lam "x" (Lam "y" (Var "x"))) (Var "z")

terminate :: Configuration -> IO()
terminate (Closure str expr env, configEnv, con) = do
   putStrLn $ "Result: " ++ show (Lam str expr, configEnv, con)
   putStrLn "Evaluation terminated."
terminate (Lam str expr, env, con) = do 
   putStrLn $ "Result: " ++ show (Lam str expr, env, con) 
   putStrLn "Evaluation terminated."

-- Example usage:
main :: IO ()
main = evalLoop (eval1 (example, [], []))