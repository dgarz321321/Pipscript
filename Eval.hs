module Eval where

import Syntax
import Text.Read (readMaybe)

-- The player's stats: each variable name paired with its value.
type Env = [(String, Integer)]

-- Find a variable's value. Using an undeclared variable is an error.
getVar :: String -> Env -> Integer
getVar name env =
    case lookup name env of
        Just n  -> n
        Nothing -> error ("Undeclared variable: " ++ name)

-- Add a variable, replacing any old value with the same name.
putVar :: String -> Integer -> Env -> Env
putVar name n env = (name, n) : filter ((/= name) . fst) env

evalValue :: Env -> Value -> Integer
evalValue _ (Number n) = n
evalValue env (Variable name) = getVar name env

-- The AST nests to the right, but arithmetic must go left to right,
-- so that 10 - 3 - 2 is 5 and not 9. We keep a running total.
evalExpr :: Env -> Expr -> Integer
evalExpr env expression =
    case expression of
        Single v     -> evalValue env v
        Plus v rest  -> go (evalValue env v) (+) rest
        Minus v rest -> go (evalValue env v) (-) rest
  where
    go total op (Single v)     = total `op` evalValue env v
    go total op (Plus v rest)  = go (total `op` evalValue env v) (+) rest
    go total op (Minus v rest) = go (total `op` evalValue env v) (-) rest

evalCond :: Env -> Cond -> Bool
evalCond env (Compare left comparison right) =
    compareWith comparison (evalExpr env left) (evalExpr env right)
  where
    compareWith GreaterThan  = (>)
    compareWith LessThan     = (<)
    compareWith GreaterEqual = (>=)
    compareWith LessEqual    = (<=)
    compareWith EqualTo      = (==)

-- Run one statement and return the updated stats.
evalStmt :: Env -> Stmt -> IO Env
evalStmt env (Say message) = do
    putStrLn message
    return env
evalStmt env (Special name n) =
    return (putVar name n env)
evalStmt env (Set name expression) =
    case lookup name env of
        Nothing -> error ("SET before SPECIAL: " ++ name)
        Just _  -> return (putVar name (evalExpr env expression) env)
evalStmt env (IfElse cond yesStmts noStmts)
    | evalCond env cond = evalStmts env yesStmts
    | otherwise         = evalStmts env noStmts
evalStmt env (Choice options) = do
    Option _ statements <- askPlayer options
    evalStmts env statements

-- Run statements in order, passing the stats from one to the next.
evalStmts :: Env -> [Stmt] -> IO Env
evalStmts env [] = return env
evalStmts env (s : rest) = do
    newEnv <- evalStmt env s
    evalStmts newEnv rest

-- Show a numbered menu and repeat until the player picks a valid number.
askPlayer :: [Option] -> IO Option
askPlayer [] = error "CHOICE needs at least one option"
askPlayer options = do
    mapM_ printOption (zip [1 :: Int ..] options)
    putStr "> "
    input <- getLine
    case readMaybe input of
        Just n | n >= 1 && n <= length options -> return (options !! (n - 1))
        _ -> do
            putStrLn "Invalid choice, try again."
            askPlayer options
  where
    printOption (n, Option label _) = putStrLn (show n ++ ") " ++ label)

evalQuest :: Env -> Quest -> IO Env
evalQuest env (Quest name statements) = do
    putStrLn ("[Quest: " ++ name ++ "]")
    newEnv <- evalStmts env statements
    putStrLn ("[Stats: " ++ showStats newEnv ++ "]")
    return newEnv

showStats :: Env -> String
showStats env = unwords [name ++ "=" ++ show n | (name, n) <- reverse env]

-- Quests run in order and share stats. Each program starts with none.
evalQuests :: Env -> [Quest] -> IO Env
evalQuests env [] = return env
evalQuests env (q : rest) = do
    newEnv <- evalQuest env q
    evalQuests newEnv rest

runProgram :: Program -> IO ()
runProgram (Program quests) = do
    _ <- evalQuests [] quests
    return ()
