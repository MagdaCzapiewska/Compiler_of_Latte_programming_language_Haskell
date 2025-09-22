module TypeChecker where

import AbsLatte
import LexLatte
import ParLatte
import ErrM

import qualified Data.Set as Set
import qualified Data.Map as Map
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.IO.Class (liftIO)
import Debug.Trace (traceM)

---------------------------------------------------------------------------------
-- Definicje data i type, instancja Show dla TypeError
---------------------------------------------------------------------------------

data Env = Env {
    variables :: Map.Map Ident (Type' BNFC'Position),
    functions :: Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position]),
    localDeclarations :: Set.Set Ident,
    currentReturnType :: Maybe (Type' BNFC'Position),
    ensuredReturn :: Bool
}

data TypeError = TypeError BNFC'Position String String
    deriving (Eq)

type TypeChecker a = ReaderT Env (Except TypeError) a

instance Show TypeError where
    show (TypeError pos msg details) = 
        case pos of
            Just (line, col) -> "Error at line " ++ show line ++ ", column " ++ show col ++ ": " ++ msg ++ " " ++ details
            Nothing -> "Error: " ++ msg ++ " " ++ details

-----------------------------------------------------------------------------------
-- Funkcje predefiniowane i funkcja pomocnicza do stworzenia środowiska z funkcjami
-----------------------------------------------------------------------------------

predefinedFunctions :: Set.Set String
predefinedFunctions = Set.fromList ["printInt", "printString", "error", "readInt", "readString"]

predefinedFunctionTypes :: Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position])
predefinedFunctionTypes = Map.fromList [
    (Ident "printInt", (Void Nothing, [Int Nothing])),
    (Ident "printString", (Void Nothing, [Str Nothing])),
    (Ident "error", (Void Nothing, [])),
    (Ident "readInt", (Int Nothing, [])),
    (Ident "readString", (Str Nothing, []))
    ]

emptyEnv :: Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position]) -> Env
emptyEnv funcs = Env Map.empty funcs Set.empty Nothing False

-------------------------------------------------------------------------------------  
-- Funkcje do sprawdzenia wstępnych warunków (unikalne nazwy funkcji, obecność funkcji main nieprzyjmującej argumentów i zwracającej int, unikalne nazwy zmiennych w obrębie argumentów jednej funkcji, brak redefinicji funkcji predefiniowanych)
------------------------------------------------------------------------------------- 

gatherFunctions :: [TopDef] -> Either TypeError (Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position]))
gatherFunctions topDefs = do
    let functionNames = Set.empty
    (updatedFunctionNames, functionsMap) <- foldM checkFunction (functionNames, Map.empty) topDefs
    checkMain topDefs
    checkPredefinedFunctions topDefs
    return $ Map.union functionsMap predefinedFunctionTypes

checkFunction :: (Set.Set String, Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position])) -> TopDef -> Either TypeError (Set.Set String, Map.Map Ident (Type' BNFC'Position, [Type' BNFC'Position]))
checkFunction (functionNames, functionsMap) (FnDef pos retType (Ident name) args _) =
    if Set.member name functionNames
        then Left (TypeError pos "Redefinition of function" name)
        else do
            checkArgumentNames pos args
            let updatedFunctionNames = Set.insert name functionNames
                argTypes = map (\(Arg _ typ _) -> typ) args
                updatedFunctionsMap = Map.insert (Ident name) (retType, argTypes) functionsMap
            return (updatedFunctionNames, updatedFunctionsMap)

checkArgumentNames :: BNFC'Position -> [Arg] -> Either TypeError ()
checkArgumentNames pos args = do
    let argNamesWithPositions = [(name, pos) | Arg pos _ (Ident name) <- args]
        argNames = map fst argNamesWithPositions
        duplicateNames = filter (\x -> length (filter (== x) argNames) > 1) argNames
    if not (null duplicateNames)
        then case head argNamesWithPositions of
                (name, Just (line, col)) -> 
                    Left (TypeError (Just (line, col)) "Duplicate argument names" (show duplicateNames))
                (_, Nothing) -> Left (TypeError Nothing "Duplicate argument names (unknown position)" (show duplicateNames))
        else Right ()

checkMain :: [TopDef] -> Either TypeError ()
checkMain topDefs = 
    case filter isMain topDefs of
        [FnDef pos (Int _) (Ident "main") [] (Block _ _)] -> Right ()
        [FnDef pos _ (Ident "main") _ _] -> Left (TypeError pos "Invalid definition of 'main'." "'main' must return 'Int' and take no arguments.")
        [] -> Left (TypeError Nothing "No function named 'main'" "")
        _  -> Left (TypeError Nothing "Multiple definitions of 'main'" "")

isMain :: TopDef -> Bool
isMain (FnDef _ _ (Ident "main") _ (Block _ _)) = True
isMain _ = False

checkPredefinedFunctions :: [TopDef] -> Either TypeError ()
checkPredefinedFunctions topDefs =
    let definedFuncs = [name | FnDef _ _ (Ident name) _ _ <- topDefs]
    in case filter (`Set.member` predefinedFunctions) definedFuncs of
        [] -> Right ()
        (name:_) -> Left (TypeError Nothing "Redefinition of predefined function" name)

-------------------------------------------------------------------------------------
-- Funkcje pomocnicze: deklaracja i szukanie zmiennej, porównywanie typów, sprawdzanie poprawności aplikacji funkcji, resetowanie zbioru lokalnych zmiennych
-------------------------------------------------------------------------------------

declareVar :: Ident -> Type' BNFC'Position -> Env -> Env
declareVar ident typ env =
    env { variables = Map.insert ident typ (variables env),
          localDeclarations = Set.insert ident (localDeclarations env) }
          
-- W obrębie jednego bloku zmienne muszą mieć unikalne nazwy
declareLocalVar :: BNFC'Position -> Type' BNFC'Position -> Ident -> Env -> TypeChecker Env
declareLocalVar pos typ ident env = do
    if Set.member ident (localDeclarations env)
        then throwError $ TypeError pos "Duplicate variable declaration in the same block:" (show ident)
        else return $ declareVar ident typ env

checkVarExists :: BNFC'Position -> Ident -> TypeChecker (Type' BNFC'Position)
checkVarExists pos ident = do
    env <- ask
    case Map.lookup ident (variables env) of
        Nothing -> throwError $ TypeError pos "Using undeclared variable" (show ident)
        Just varType -> return varType

compareTypes :: Type -> Type -> Bool
compareTypes (Int _) (Int _) = True
compareTypes (Str _) (Str _) = True
compareTypes (Bool _) (Bool _) = True
compareTypes (Void _) (Void _) = True
compareTypes (Fun _ retType1 argTypes1) (Fun _ retType2 argTypes2) =
    compareTypes retType1 retType2 && all (uncurry compareTypes) (zip argTypes1 argTypes2)
compareTypes _ _ = False

checkFunctionCall :: BNFC'Position -> Ident -> [Type' BNFC'Position] -> TypeChecker (Type' BNFC'Position)
checkFunctionCall pos ident argTypes = do
    env <- ask
    case Map.lookup ident (functions env) of
        Nothing -> throwError $ TypeError pos "Using undeclared function" (show ident)
        Just (retType, paramTypes) -> do
            unless (length paramTypes == length argTypes) $
                throwError $ TypeError pos "Incorrect number of arguments in function call" (show ident)
            unless (all (uncurry compareTypes) (zip argTypes paramTypes)) $
                throwError $ TypeError pos "Incorrect argument types in function call" (show ident)
            return retType


newBlock :: Env -> Env
newBlock env = env { localDeclarations = Set.empty }

--------------------------------------------------------------------------------------
-- Funkcje do sprawdzania poprawności wszystkich funkcji po wstępnym sprawdzeniu nazw
--------------------------------------------------------------------------------------

checkProgram :: Program -> Either TypeError ()
checkProgram (Program _ topDefs) = do
    functionsMap <- gatherFunctions topDefs
    runExcept $ runReaderT (checkTopDefs topDefs) (emptyEnv functionsMap)
    
checkTopDefs :: [TopDef] -> TypeChecker ()
checkTopDefs [] = return ()
checkTopDefs (def:defs) = do
    _ <- checkTopDef def
    checkTopDefs defs -- puszczam w starym środowisku, nie nowym

checkTopDef :: TopDef -> TypeChecker Env
checkTopDef (FnDef pos retType name args (Block _ stmts)) = do
    env <- ask
    let argEnv = foldl (\e (Arg _ typ ident) -> declareVar ident typ e) env args
        envWithReturnType = argEnv { currentReturnType = Just retType, ensuredReturn = False }
    newEnv <- local (const envWithReturnType) $ checkStatements stmts envWithReturnType
    when (retType /= Void pos && not (ensuredReturn newEnv)) $
        throwError $ TypeError pos "Missing return in non-void function" (show name)
    return newEnv

checkItem :: Type' BNFC'Position -> Env -> Item -> TypeChecker Env
checkItem typ env item = case item of
    NoInit pos ident -> declareLocalVar pos typ ident env
    Init pos ident expr -> do
        exprType <- checkExpr expr
        if compareTypes typ exprType
            then declareLocalVar pos typ ident env
            else throwError $ TypeError pos "Initialization with incorrect type" (show ident)

checkBlock :: Block -> TypeChecker Env
checkBlock (Block _ stmts) = do
  env <- ask
  let envWithEmptyLocals = env { localDeclarations = Set.empty }
  finalEnv <- checkStatements stmts envWithEmptyLocals
  return finalEnv

checkStatements :: [Stmt] -> Env -> TypeChecker Env
checkStatements [] env = return env
checkStatements (s:ss) env = do
    newEnv <- local (const env) $ checkStatement s
    checkStatements ss newEnv
    
checkStatement :: Stmt -> TypeChecker Env
checkStatement stmt = case stmt of
    Empty _ -> ask 
    BStmt _ block -> do
    -- Jeśli w bloku mamy return, możemy rzucić ensuredReturn dalej
        env <- ask
        newEnv <- checkBlock block
        if ensuredReturn newEnv
            then return env { ensuredReturn = True }
            else return env
    Decl _ typ items -> do
        env <- ask
        foldM (checkItem typ) env items
    Ass pos ident expr -> do
        varType <- checkVarExists pos ident
        exprType <- checkExpr expr
        unless (compareTypes varType exprType) $
            throwError $ TypeError pos "Assignment with incorrect type" (show ident)
        ask
    Incr pos ident -> do
        varType <- checkVarExists pos ident
        unless (compareTypes varType (Int pos)) $
            throwError $ TypeError pos "Increment applied to non-integer" (show ident)
        ask
    Decr pos ident -> do
        varType <- checkVarExists pos ident
        unless (compareTypes varType (Int pos)) $
            throwError $ TypeError pos "Decrement applied to non-integer" (show ident)
        ask
    Ret pos expr -> do
        env <- ask
        expectedType <- case currentReturnType env of
            Just t -> return t
            Nothing -> throwError $ TypeError pos "Return outside of function body" ""
        exprType <- checkExpr expr
        unless (compareTypes expectedType exprType) $
            throwError $ TypeError pos "Incorrect return type" ""
        return env { ensuredReturn = True }
    VRet pos -> do
        env <- ask
        case currentReturnType env of
            Just (Void _) -> return env
            _ -> throwError $ TypeError pos "Void return in a non-void function" ""
        return env    
    Cond pos cond stmt -> do
        env <- ask
        condType <- checkExpr cond
        unless (compareTypes condType (Bool pos)) $
            throwError $ TypeError pos "Condition must be boolean in if statement" ""
        -- Sprawdzamy, czy warunek jest stały i prawdziwy
        let guaranteedTrue = evaluateCondition cond == Just True
        newEnv <- checkStatement stmt
        -- Jeśli warunek jest zawsze prawdziwy, propagujemy ensuredReturn
        if guaranteedTrue && ensuredReturn newEnv
            then return newEnv { ensuredReturn = True }
            else return newEnv { ensuredReturn = (ensuredReturn env) } 
    CondElse pos cond stmt1 stmt2 -> do
        env <- ask
        condType <- checkExpr cond
        unless (compareTypes condType (Bool pos)) $
            throwError $ TypeError pos "Condition must be boolean in if-else statement" ""
        -- Sprawdzamy, czy warunek jest stały i prawdziwy
        let guaranteedTrue = evaluateCondition cond == Just True
            guaranteedFalse = evaluateCondition cond == Just False
        env1 <- checkStatement stmt1
        env2 <- checkStatement stmt2
        -- Jeśli warunek if wylicza się do False i z gałęzi else rzucamy ensuredReturn
        if guaranteedFalse && ensuredReturn env2
            then return env2 { ensuredReturn = True }
        -- Jeśli warunek if wylicza się do True i z gałęzi if rzucamy ensuredReturn
        else if guaranteedTrue && ensuredReturn env1
            then return env1 { ensuredReturn = True }
        -- Jeśli w obu gałęziach jest ensuredReturn, propagujemy go
        else if ensuredReturn env1 && ensuredReturn env2
            then return env { ensuredReturn = True }
        else return env
    While pos cond stmt -> do
        env <- ask
        condType <- checkExpr cond
        unless (compareTypes condType (Bool pos)) $
            throwError $ TypeError pos "Condition must be boolean in while loop" ""
        -- Sprawdzamy, czy warunek jest stały i prawdziwy
        let guaranteedTrue = evaluateCondition cond == Just True
        newEnv <- checkStatement stmt
        -- Jeśli warunek while jest zawsze prawdziwy i z bloku while rzucamy ensuredReturn, możemy go przekazać
        if guaranteedTrue && ensuredReturn newEnv
            then return newEnv { ensuredReturn = True }
            else return newEnv { ensuredReturn = (ensuredReturn env) }
    SExp _ expr -> do
        void $ checkExpr expr
        ask
        
----------------------------------------------------------------------------------
-- Funkcja do sprawdzania, czy warunek da się określić, jaka jest wartość warunku i jaka jest to wartość
----------------------------------------------------------------------------------

evaluateCondition :: Expr -> Maybe Bool
evaluateCondition expr = case expr of
    ELitTrue _  -> Just True
    ELitFalse _ -> Just False
    Not _ e     -> not <$> evaluateCondition e
    EAnd _ e1 e2 -> case (evaluateCondition e1, evaluateCondition e2) of
        (Just False, _) -> Just False
        (_, Just False) -> Just False
        (Just True, Just True) -> Just True
        _ -> Nothing
    EOr _ e1 e2 -> case (evaluateCondition e1, evaluateCondition e2) of
        (Just True, _) -> Just True
        (_, Just True) -> Just True
        (Just False, Just False) -> Just False
        _ -> Nothing
    ERel _ e1 op e2 -> case (e1, e2, op) of
        (ELitInt _ v1, ELitInt _ v2, EQU _) -> Just (v1 == v2)
        (ELitInt _ v1, ELitInt _ v2, NE _)  -> Just (v1 /= v2)
        (ELitInt _ v1, ELitInt _ v2, LTH _) -> Just (v1 < v2)
        (ELitInt _ v1, ELitInt _ v2, LE _)  -> Just (v1 <= v2)
        (ELitInt _ v1, ELitInt _ v2, GTH _) -> Just (v1 > v2)
        (ELitInt _ v1, ELitInt _ v2, GE _)  -> Just (v1 >= v2)
        _ -> Nothing
    _ -> Nothing

----------------------------------------------------------------------------------
-- Funkcja do sprawdzania poprawności wyrażeń
----------------------------------------------------------------------------------

checkExpr :: Expr -> TypeChecker (Type' BNFC'Position)
checkExpr expr = case expr of
    EVar pos ident -> checkVarExists pos ident
    ELitInt pos _ -> return $ Int pos
    ELitTrue pos -> return $ Bool pos
    ELitFalse pos -> return $ Bool pos
    EApp pos ident exprs -> do
        argTypes <- mapM checkExpr exprs
        checkFunctionCall pos ident argTypes
    EString pos _ -> return $ Str pos
    Neg pos expr -> do
        exprType <- checkExpr expr
        if compareTypes exprType (Int pos)
            then return $ Int pos
            else throwError $ TypeError pos "Negation applied to non-integer" ""
    Not pos expr -> do
        exprType <- checkExpr expr
        if compareTypes exprType (Bool pos)
            then return $ Bool pos
            else throwError $ TypeError pos "Logical negation applied to non-boolean" ""
    EMul pos expr1 op expr2 -> do
        exprType1 <- checkExpr expr1
        exprType2 <- checkExpr expr2
        case (exprType1, exprType2) of
            (Int _, Int _) -> return $ Int pos
            _ -> throwError $ TypeError pos "Arithmetic operation (multiplication, division or modulo) applied to non-integer" ""
    EAdd pos expr1 op expr2 -> do
        exprType1 <- checkExpr expr1
        exprType2 <- checkExpr expr2
        case op of
            Plus _ -> case (exprType1, exprType2) of
                (Int _, Int _) -> return $ Int pos
                (Str _, Str _) -> return $ Str pos
                _ -> throwError $ TypeError pos "Operator '+' requires either two integers (addition) or two strings (concatenation)" ""
            Minus _ -> case (exprType1, exprType2) of
                (Int _, Int _) -> return $ Int pos
                _ -> throwError $ TypeError pos "Subtraction applied to non-integer" ""
    ERel pos expr1 op expr2 -> do
        exprType1 <- checkExpr expr1
        exprType2 <- checkExpr expr2
        case (exprType1, exprType2) of
            (Int _, Int _) -> return $ Bool pos
            (Bool _, Bool _) -> 
                case op of
                    EQU _ -> return $ Bool pos
                    NE _  -> return $ Bool pos
                    _   -> throwError $ TypeError pos "Relational operation other than '==' or '!=' applied to booleans" ""
                -- Obsługa błędów dla niezgodnych typów operandów
            _ -> throwError $ TypeError pos "Relational operation applied to incompatible types" ""

    EAnd pos expr1 expr2 -> do
        exprType1 <- checkExpr expr1
        exprType2 <- checkExpr expr2
        if (compareTypes exprType1 (Bool pos)) && (compareTypes exprType2 (Bool pos))
            then return $ Bool pos
            else throwError $ TypeError pos "Logical AND applied to non-boolean" ""
    EOr pos expr1 expr2 -> do
        exprType1 <- checkExpr expr1
        exprType2 <- checkExpr expr2
        if (compareTypes exprType1 (Bool pos)) && (compareTypes exprType2 (Bool pos))
            then return $ Bool pos
            else throwError $ TypeError pos "Logical OR applied to non-boolean" ""
