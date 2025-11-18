-- Data type for lambda calculus expressions
data Expr = Var String | Lam String Expr | App Expr Expr | Closure String Expr Environment | Zero | Succ Expr
  deriving (Eq, Show, Read)

-- Type synonym for environments
type Environment = [(String, Expr)]

-- Type synonym for frames in the continuation stack
data Frame = AppFrame Expr | LamFrame String Expr
  deriving (Eq, Show, Read)

type Continuation = [Frame]

-- Type synonym for configurations
type Configuration = (Expr, Environment, Continuation)

-- Function for variable look-up in environments
lookup' :: String -> Environment -> Maybe Expr
lookup' name ((var, expr) : env)
  | name == var = Just expr
  | otherwise = lookup' name env
lookup' _ _ = Nothing

-- Function for one-step evaluation (modified based on provided rules)
eval1 :: Configuration -> Configuration

-- Rule 1: Simple variable look-up with closures
eval1 (Var x, env, cont) = case lookup' x env of
  Just x -> (x, env, cont)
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

--rule 6
eval1 (Succ (Var x), env, cont) = case lookup' x env of
  Just x -> (Succ x, env, cont)
  Nothing   -> error "Variable not bound in environment"

--rule 7
eval1 (expr, env, cont)
  | LamFrame str exprLam <- head cont = (exprLam, (str, expr) : env, tail cont)
  | otherwise = error "Unexpected continuation frame"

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
isTerminated (Zero, _, []) = True
isTerminated (Succ (Var var), _, _) = False
isTerminated (Succ _, _, []) = True
isTerminated (_, _, []) = True
isTerminated (_, _, _) = False

testSucc3 :: Configuration
testSucc3 = (App (Lam "x" (Succ (Var "x"))) (Succ (Succ Zero)), [], [])

-- Example usage:
main :: IO ()
main = do

  putStrLn "\nTesting Succ:"
  evalLoop (eval1 testSucc3)

-- Helper function to display the result upon termination
terminateEvaluation :: Configuration -> IO()
terminateEvaluation (Closure str expr env, configEnv, con) = do
  putStrLn $ "Result: " ++ show (Lam str expr, configEnv, con)
  putStrLn "Evaluation terminated."
terminateEvaluation (Lam str expr, env, con) = do
  putStrLn $ "Result: " ++ show (Lam str expr, env, con)
  putStrLn "Evaluation terminated."

terminateEvaluation (Zero, env, con) = do
  putStrLn $ "Result: " ++ show (Zero, env, con)
  putStrLn "Evaluation terminated."

terminateEvaluation (Succ expr, env, con) = do
  putStrLn $ "Result: Succ " ++ show (expr, env, con)
  putStrLn "Evaluation terminated."