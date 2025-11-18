-- Data type for lambda calculus expressions
data Expr = Var String | Lam String Expr | App Expr Expr | Closure String Expr Environment
  deriving (Eq, Show, Read)

-- Type synonym for environments
type Environment = [(String, Expr)]

-- Type synonym for frames in the continuation stack
data Frame = AppFrame Expr | LamFrame String Expr
  deriving (Eq, Show, Read)
type Continuation = [Frame]

-- Type synonym for configurations
type Configuration = (Expr, Environment, Continuation)

lookup' :: String -> Environment -> Maybe Expr
lookup' name env =
  if not (null env)
    then
      let (var, expr) = head env
      in
        if name == var
          then Just expr
          else lookup' name (tail env)
    else
      Nothing

-- Function for one-step evaluation (modified based on provided rules)
eval1 :: Configuration -> Configuration

-- Rule 1: Simple variable look-up with closures
eval1 (Var x, env, cont) = case lookup' x env of
  Just expr -> (expr, env, cont)
  Nothing   -> error "Variable not bound in environment"

-- Rule 2: Application
eval1 (App e1 e2, env, cont) = (e1, env, AppFrame e2 : cont)

-- Rule 3: Function
eval1 (Lam x body, env, cont) = (Closure x body env, env, cont)

-- Rule 4: AppFrame (missing Left frame)
eval1 (Closure var expr env, configEnv, AppFrame exprApp : cont) =
  (exprApp, env, LamFrame var expr : cont)

-- Rule 5: LamFrame
eval1 (Closure var expr env, configEnv, LamFrame str exprLam : cont) =
  (exprLam, (str, Closure var expr env) : env, cont)


evalLoop :: Configuration -> IO ()
evalLoop config = do
  putStrLn $ "Current Configuration: " ++ show config
  putStrLn "-----------------------------------------------------------------------------------"
  if isTerminated config
    then terminateEvaluation config
    else evalLoop (eval1 config)

-- Helper function to check if evaluation is terminated
isTerminated :: Configuration -> Bool
isTerminated (App _ _, _, _) = False
isTerminated (Var _, _, []) = False
isTerminated (_, _, []) = True
isTerminated (_, _, _) = False

exampleExpr :: Expr
exampleExpr = App (Lam "v"
                   (App (App (Var "v") (Lam "z" (Var "z")))
                        (App (Lam "v" (App (App (Var "v") (Lam "x" (Lam "y" (Var "x")))) (Lam "z" (Var "z"))))
                            (Lam "x" (Lam "y" (Var "x"))))))
                 (Lam "x" (Lam "y" (Var "y")))

testRule1 :: Configuration
testRule1 = (Var "x", [("x", Lam "y" (Var "y")), ("y", Var "z")], [])

testRule2 :: Configuration
testRule2 = (App (Lam "x" (Var "x")) (Lam "y" (Var "y")), [], [])

testRule3 :: Configuration
testRule3 = (Lam "x" (Var "x"), [("y", Var "z")], [])

testRule4 :: Configuration
testRule4 = (Var "x", [("x", Lam "y" (Var "y")), ("y", Var "z")], [AppFrame (Lam "a" (Var "a"))])

testRule5 :: Configuration
testRule5 = (Closure "x" (Var "x") [], [], [LamFrame "b" (Var "b")])
-- Example usage:
main :: IO ()
main = do
  putStrLn "Testing exampleExpr:"
  evalLoop (eval1 (exampleExpr, [], []))

  putStrLn "\nTesting testRule1:"
  evalLoop (eval1 testRule1)

  putStrLn "\nTesting Rule 2 (Application):"
  evalLoop (eval1 testRule2)

  putStrLn "\nTesting Rule 3:"
  evalLoop (eval1 testRule3)

  putStrLn "\nTesting Rule 4:"
  evalLoop (eval1 testRule4)

  putStrLn "\nTesting Rule 5:"
  evalLoop (eval1 testRule5)

-- Helper function to display the result upon termination
terminateEvaluation :: Configuration -> IO()
terminateEvaluation (Closure str expr env, configEnv, con) = do
  putStrLn $ "Result: " ++ show (Lam str expr, configEnv, con)
  putStrLn "Evaluation terminated."
terminateEvaluation (Lam str expr, env, con) = do 
  putStrLn $ "Result: " ++ show (Lam str expr, env, con) 
  putStrLn "Evaluation terminated."