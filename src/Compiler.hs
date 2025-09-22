module Compiler where

import AbsLatte
import LexLatte
import ParLatte
import ErrM
import System.IO
import System.Exit
import System.Directory
import System.FilePath
import System.Process (callCommand)
import Control.Monad
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.List (intercalate, isPrefixOf, isInfixOf)
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.IO.Class (liftIO)
import Debug.Trace (traceM)

---------------------------------------------------------------------------------
-- Definicje data i type
---------------------------------------------------------------------------------

data Env = Env {
    regCounter :: Int,                             -- Licznik rejestrów
    labelCounter :: Int,                           -- Licznik etykiet
    stringCounter :: Int,                          -- Licznik stringów
    varCounter :: Map.Map Ident Int,               -- Mapa, gdzie każdej zmiennej jest przypisany numer pierwszego wolnego sufiksu do nazwy rejestru przechowującego zmienną
    varLocations :: Map.Map Ident [(String, Type)],-- Mapa, gdzie każdej zmiennej jest przypisana lista (rejestr, typ) (lista w celu obsługi przesłaniania w blokach)
    resultReg :: (Int, Type),                      -- Rejestr, w którym przechowywany jest wynik ostatniego wyrażenia i typ
    funcEnv :: Map.Map Ident Type,                 -- Mapa funkcji na typ zwracany
    stringLiterals :: Map.Map String String,       -- Mapa przypisująca unikalną nazwę zmiennej globalnej do tekstu
    currentLabel :: Int,                           -- Numer etykiety, której kod jest aktualnie generowany
    lcse :: Map.Map (String, String, String) Int   -- Mapa przypisująca numer rejestru do reprezentacji rhs, które było do niego przypisane
}

type Compiler a = ReaderT Env IO a

-----------------------------------------------------------------------------------
-- Funkcje predefiniowane i main - typy wartości zwracanych
-----------------------------------------------------------------------------------

predefinedFunctions = Map.fromList [
    (Ident "printInt", Void Nothing),
    (Ident "printString", Void Nothing),
    (Ident "error", Void Nothing),
    (Ident "readInt", Int Nothing),
    (Ident "readString", Str Nothing),
    (Ident "concat", Str Nothing),
    (Ident "main", Int Nothing)
    ]

-----------------------------------------------------------------------------------
-- Funkcja uruchamiająca kompilator
-----------------------------------------------------------------------------------

runCompiler :: Program -> Env -> IO (Env, String)
runCompiler program env = do
    let result = runReaderT (generateLLVMProgram program) env
    result

generateLLVMProgram :: Program -> Compiler (Env, String)
generateLLVMProgram (Program _ defs) = do
    env <- ask
    generateTopDefs defs env

generateTopDefs :: [TopDef] -> Env -> Compiler (Env, String)
generateTopDefs [] env = return (env, "")
generateTopDefs (def:defs) env = do
    (env1, code1) <- generateTopDef def env
    (env2, code2) <- generateTopDefs defs env1
    return (env2, code1 ++ code2)

llvmType :: Type -> String
llvmType (Int _) = "i32"
llvmType (Str _) = "i8*"
llvmType (Bool _) = "i1"  -- Boolean to "i1"
llvmType (Void _) = "void"  -- Void type to "void"
llvmType _ = error "Unknown type"

generateTopDef :: TopDef -> Env -> Compiler (Env, String)
generateTopDef (FnDef _ retType (Ident funName) args block) env = do
    let initialEnv = Env 0 1 (stringCounter env) Map.empty Map.empty (0, Void Nothing) (funcEnv env) (stringLiterals env) 0 Map.empty-- labelCounter na 1, ponieważ zaczniemy od etykiety
    
    let allocateArgs env args = foldl (\e (Arg _ typ (Ident name)) -> 
            let reg = "%" ++ name ++ "_0"
            in e { varCounter = Map.insert (Ident name) 1 (varCounter e),
                   varLocations = Map.insert (Ident name) [(reg, typ)] (varLocations e) })
          env args

    let envWithArgs = allocateArgs initialEnv args

    let llvmArgs = map (\(Arg _ typ (Ident name)) -> llvmType typ ++ " %" ++ name ++ "_0") args
    let argsString = intercalate ", " llvmArgs

    let name = if funName `elem` ["main"]
               then (Ident funName)
               else prefixFunctionName (Ident funName)

    let functionHeader = "define " ++ llvmType retType ++ " @" ++ onlyName name ++ "(" ++ argsString ++ ") {\n"
    let firstLabel = " L0:\n"

    (envAfterBlock, blockCode) <- local (const envWithArgs) (generateBlock block)
    
    let optional_reg = "%r" ++ show (regCounter envAfterBlock) -- to w razie czego nie ma znaczenia przy zwracaniu środowiska (nie trzeba go aktualizować)
    let optional_ret_code = "  " ++ optional_reg ++ " = bitcast [1 x i8]* @str0 to i8*" ++ "\n" ++ "  ret i8* " ++ optional_reg ++ "\n"
    
    let defaultRet = case retType of
            Int _ -> "  ret i32 0\n"
            Bool _ -> "  ret i1 0\n"
            Str _ -> optional_ret_code
            Void _ -> "  ret void\n"
            _ -> error "Unsupported return type"

    let blockLines = lines blockCode
    let finalBlockCode
          | null blockLines = defaultRet
          | not ("  ret" `isPrefixOf` last blockLines) && "phi" `isInfixOf` last blockLines =
              unlines (init blockLines) ++ defaultRet -- Mamy ostatnią etykietę Cond, CondElse, EAnd lub EOr jako SExp, phi niepotrzebne
          | not ("  ret" `isPrefixOf` last blockLines) && ":" `isInfixOf` last blockLines  && null (init blockLines) =
              unlines (blockLines) ++ defaultRet  -- Mamy jedynie etykietę L0 i nic więcej
          | not ("  ret" `isPrefixOf` last blockLines) && ":" `isInfixOf` last blockLines  && "br" `isInfixOf` last (init blockLines) =
              unlines (blockLines) ++ defaultRet  -- Mamy ostatnią etykietę While
          | not ("  ret" `isPrefixOf` last blockLines) && ":" `isInfixOf` last blockLines  && "ret" `isInfixOf` last (init blockLines) =
              unlines (init blockLines) -- Mamy returna, po którym jest dodana etykieta w celu oznaczenia bloków prostych
          | not ("  ret" `isPrefixOf` last blockLines) = blockCode ++ defaultRet
          | otherwise = blockCode

    let functionEnd = "}\n"

    let functionCode = functionHeader ++ firstLabel ++ finalBlockCode ++ functionEnd
    return (envAfterBlock, functionCode)

-----------------------------------------------------------------------------------
-- Funkcje do tworzenia środowiska początkowego
-----------------------------------------------------------------------------------

prefixFunctionName :: Ident -> Ident
prefixFunctionName (Ident name) = Ident ("fun_" ++ name)

onlyName :: Ident -> String
onlyName (Ident name) = name

collectFuncEnv :: Env -> TopDef -> Env
collectFuncEnv env (FnDef _ retType (Ident funName) _ _) =
    env { funcEnv = Map.insert (prefixFunctionName (Ident funName)) retType (funcEnv env) }

gatherFunctions :: Program -> Env -> Env
gatherFunctions (Program _ defs) env =
    foldl collectFuncEnv env defs
    
initializeEnvWithFunctions :: Program -> Env
initializeEnvWithFunctions program = 
    let initialEnv = Env 0 1 1 Map.empty Map.empty (0, Void Nothing) predefinedFunctions (Map.singleton "" "str0") 0 Map.empty
    in gatherFunctions program initialEnv

-----------------------------------------------------------------------------------
-- Funkcje tworzące pliki .ll i .bc
-----------------------------------------------------------------------------------

generateGlobalStringDecls :: Env -> String
generateGlobalStringDecls env =
    Map.foldrWithKey
        (\val name acc ->
            acc ++
            "@" ++ name ++ " = internal constant [" ++ show (length val + 1) ++ " x i8] c\"" ++ val ++ "\\00\"\n")
        "" (stringLiterals env)

generateLLVM :: Program -> FilePath -> IO ()
generateLLVM tree llvmFile = do
    let declaredFunctions =
            "declare void @printInt(i32)\n" ++
            "declare void @printString(i8*)\n" ++
            "declare void @error()\n" ++
            "declare i32 @readInt()\n" ++
            "declare i8* @readString()\n"++
            "declare i8* @concat(i8*, i8*)\n\n"

    let initialEnv = initializeEnvWithFunctions tree

    (finalEnv, llvmCode) <- runCompiler tree initialEnv

    let globalStringDecls = generateGlobalStringDecls finalEnv
    let llvmCodeWithDeclarations = declaredFunctions ++ globalStringDecls ++ "\n" ++ llvmCode
    
    writeFile llvmFile llvmCodeWithDeclarations
    -- putStrLn $ "LLVM code written to: " ++ llvmFile

generateBitcode :: FilePath -> FilePath -> IO ()
generateBitcode llvmFile bcFile = do
    let llvmAsCommand = "llvm-as " ++ llvmFile ++ " -o " ++ bcFile
    callCommand llvmAsCommand

    let linkCommand = "llvm-link " ++ bcFile ++ " " ++ "lib/runtime.bc -o " ++ bcFile
    callCommand linkCommand
    -- putStrLn $ "Bitcode generated and linked: " ++ bcFile

-----------------------------------------------------------------------------------
-- Funkcje pomocnicze dla deklaracji zmiennych
-----------------------------------------------------------------------------------

generateDeclarations :: Type -> [Item] -> Env -> Compiler (Env, String)
generateDeclarations typ items env = foldM (\(env', code) item -> do
    case item of
        NoInit _ ident -> do
            let (env'', initCode) = generateVarCodeNoInit typ ident env'
            return (env'', code ++ initCode)
        Init _ ident expr -> do
            (env'', exprCode) <- generateInitFromExpr expr typ ident env'
            return (env'', code ++ exprCode)
  ) (env, "") items

generateVarCodeNoInit :: Type -> Ident -> Env -> (Env, String)
generateVarCodeNoInit typ ident env =
    let
        regSuffix = Map.findWithDefault 0 ident (varCounter env)
        regName = "%" ++ onlyName ident ++ "_" ++ show regSuffix
        updatedVarCounter = Map.insert ident (regSuffix + 1) (varCounter env)
        updatedVarLocations = Map.insertWith (\new old -> old ++ new) ident [(regName, typ)] (varLocations env)

        (regAssignCode, updatedEnv) = case typ of
            Str _ -> 
                let regAssignCode = "  " ++ regName ++ " = bitcast [1 x i8]* @str0 to i8*\n"
                    updatedEnv' = env { varCounter = updatedVarCounter, varLocations = updatedVarLocations }
                in (regAssignCode, updatedEnv')
            Int _ -> 
                let updatedVarLocations' = Map.insertWith (\new old -> old ++ new) ident [("0", typ)] (varLocations env)
                    updatedEnv' = env { varLocations = updatedVarLocations' }
                in ("", updatedEnv')
            Bool _ -> 
                let updatedVarLocations' = Map.insertWith (\new old -> old ++ new) ident [("0", typ)] (varLocations env)
                    updatedEnv' = env { varLocations = updatedVarLocations' }
                in ("", updatedEnv')
            _ -> error "Unsupported type for NoInit"
    in (updatedEnv, regAssignCode)

generateInitFromExpr :: Expr -> Type -> Ident -> Env -> Compiler (Env, String)
generateInitFromExpr expr typ ident env = do
    (env', exprVal, exprCode) <- local (const env) (generateExprNoLit expr)
    let updatedVarLocations = Map.insertWith (\new old -> old ++ new) ident [(exprVal, typ)] (varLocations env')

    let updatedEnv = env' { varLocations = updatedVarLocations }
    let code = exprCode
    return (updatedEnv, code)

-----------------------------------------------------------------------------------
-- Funkcje generujące kod dla instrukcji
-----------------------------------------------------------------------------------

generateBlock :: Block -> Compiler (Env, String)
generateBlock (Block _ stmts) = do
    env <- ask
    (newEnv, code) <- generateStatements stmts env
    return (newEnv, code)

generateStatements :: [Stmt] -> Env -> Compiler (Env, String)
generateStatements [] env = return (env, "")
generateStatements (stmt:stmts) env = do
    (newEnv, code1) <- local (const env) (generateStatement stmt)
    (finalEnv, code2) <- generateStatements stmts newEnv
    return (finalEnv, code1 ++ code2)

generateStatement :: Stmt -> Compiler (Env, String)
generateStatement stmt = case stmt of
    Empty _ -> do
        env <- ask
        return (env, "")
    BStmt _ block -> do
        env <- ask
        let savedVarLocations = varLocations env
        (newEnv, blockCode) <- generateBlock block
        let correctedVarLocations = Map.foldrWithKey (\ident newLocs acc ->
                case Map.lookup ident savedVarLocations of
                    Just savedLocs -> 
                        if length newLocs > length savedLocs
                        then let correctedLocs = if null newLocs then newLocs else init newLocs
                             in Map.insert ident correctedLocs acc
                        else Map.insert ident newLocs acc
                    Nothing ->
                        let correctedLocs = if null newLocs then newLocs else init newLocs
                        in Map.insert ident correctedLocs acc ) (varLocations newEnv) (varLocations newEnv)
        let restoredEnv = newEnv { varLocations = correctedVarLocations }
        return (restoredEnv, blockCode)
    Decl _ typ items -> do
        env <- ask
        (env', code) <- generateDeclarations typ items env
        return (env', code)
    Ass _ ident expr -> do
        (env', exprVal, exprCode) <- generateExprNoLit expr
        let (_, regType) = resultReg env'
        let updatedVarLocations = Map.update (\locs -> Just (if null locs 
                                                          then [(exprVal, regType)] 
                                                          else init locs ++ [(exprVal, regType)])) 
                                            ident (varLocations env')
        let updatedEnv = env' { varLocations = updatedVarLocations }
        return (updatedEnv, exprCode)
    Incr _ ident -> do
        env <- ask
        let locs = Map.findWithDefault [] ident (varLocations env)
        if null locs
            then return (env, "")
        else do
            let (oldReg, regType) = last locs
            let newRegSuffix = regCounter env
            let newReg = "%r" ++ show newRegSuffix

            let incrementCode = "  " ++ newReg ++ " = add " ++ llvmType regType ++ " " ++ oldReg ++ ", 1\n"
            
            let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun env newReg incrementCode newRegSuffix ("add", oldReg, "1")
            let updatedVarLocations = Map.update (\locs -> Just (if null locs then [(lcseReg, regType)] else init locs ++ [(lcseReg, regType)])) ident (varLocations env)
            let updatedEnv = lcseEnv { regCounter = regCounter env + 1, varLocations = updatedVarLocations }
            return (updatedEnv, lcseCode)
    Decr _ ident -> do
        env <- ask
        let locs = Map.findWithDefault [] ident (varLocations env)
        if null locs
            then return (env, "")
        else do
            let (oldReg, regType) = last locs
            let newRegSuffix = regCounter env
            let newReg = "%r" ++ show newRegSuffix

            let decrementCode = "  " ++ newReg ++ " = sub " ++ llvmType regType ++ " " ++ oldReg ++ ", 1\n"
            
            let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun env newReg decrementCode newRegSuffix ("sub", oldReg, "1")
            let updatedVarLocations = Map.update (\locs -> Just (if null locs then [(lcseReg, regType)] else init locs ++ [(lcseReg, regType)])) ident (varLocations env)
            let updatedEnv = lcseEnv { regCounter = regCounter env + 1, varLocations = updatedVarLocations }
            return (updatedEnv, decrementCode)
    Ret _ expr -> do
        (env', exprVal, exprCode) <- generateExprNoLit expr
        let (reg, regType) = resultReg env'
        let returnCode = "  ret " ++ llvmType regType ++ " " ++ exprVal ++ "\n"
        let label = " L" ++ show (labelCounter env') ++ ":\n"
        let updatedEnv = env' { labelCounter = labelCounter env' + 1, currentLabel = labelCounter env', lcse = Map.empty}
        return (updatedEnv, exprCode ++ returnCode ++ label)
    VRet _ -> do
        env <- ask
        let returnCode = "  ret void\n"
        let label = " L" ++ show (labelCounter env) ++ ":\n"
        let updatedEnv = env { labelCounter = labelCounter env + 1, currentLabel = labelCounter env, lcse = Map.empty}
        return (updatedEnv, returnCode ++ label)
    Cond _ cond stmt -> do
        (env', condVal, condCode) <- generateExprNoLit cond
        let trueLabel = "L" ++ show (labelCounter env')
        let endLabel = "L" ++ show (labelCounter env' + 1)
        let jumpCode = "  br i1 " ++ condVal ++ ", label %" ++ trueLabel ++ ", label %" ++ endLabel ++ "\n"
        let endJumpCode = "  br label %" ++ endLabel ++ "\n"
        let envAfterCond = env' { labelCounter = labelCounter env' + 2, currentLabel = labelCounter env', lcse = Map.empty}
        (envAfterStmt, stmtCode) <- local (const envAfterCond) (generateStatement stmt)

        let (updatedEnv, phiCode) = Map.foldrWithKey (\ident locs (envAcc, acc) ->
                case Map.lookup ident (varLocations envAfterCond) of
                    Just condLocs -> do
                        let (lastRegCond, regTypeCond) = if null condLocs then ("undef", undefined) else last condLocs
                        let (lastRegStmt, regTypeStmt) = if null locs then ("undef", undefined) else last locs

                        if lastRegCond == "undef" || lastRegStmt == "undef" then
                            (envAcc, acc)
                        else do
                            let newRegSuffix = Map.findWithDefault 0 ident (varCounter envAcc)
                            let newReg = "%" ++ onlyName ident ++ "_" ++ show newRegSuffix

                            let phiInstr = "  " ++ newReg ++ " = phi " ++ llvmType regTypeCond ++ " [" ++ lastRegCond ++ ", %L" ++ show (currentLabel env') ++ "], [" ++ lastRegStmt ++ ", %L" ++ show (currentLabel envAfterStmt) ++ "]\n"

                            let updatedVarLocations = if null locs
                                                      then Map.insert ident [(newReg, regTypeCond)] (varLocations envAcc)
                                                      else Map.update (\locs -> Just (init locs ++ [(newReg, regTypeCond)])) ident (varLocations envAcc)

                            let updatedEnv = envAcc { varCounter = Map.insert ident (newRegSuffix + 1) (varCounter envAcc), varLocations = updatedVarLocations }

                            (updatedEnv, acc ++ phiInstr)
                    Nothing -> (envAcc, acc)                 ) (envAfterStmt, "") (varLocations envAfterStmt)

        let code = condCode ++ jumpCode ++
                   " " ++ trueLabel ++ ":\n" ++ stmtCode ++ endJumpCode ++
                   " " ++ endLabel ++ ":\n" ++ phiCode

        let finalEnv = updatedEnv { currentLabel = labelCounter env' + 1, lcse = Map.empty}
        return (finalEnv, code)
    CondElse _ cond stmt1 stmt2 -> do
        (env', condVal, condCode) <- generateExprNoLit cond

        let trueLabel = "L" ++ show (labelCounter env')
        let falseLabel = "L" ++ show (labelCounter env' + 1)
        let endLabel = "L" ++ show (labelCounter env' + 2)
        let jumpCode = "  br i1 " ++ condVal ++ ", label %" ++ trueLabel ++ ", label %" ++ falseLabel ++ "\n"
        let endJumpCode = "  br label %" ++ endLabel ++ "\n"
        
        let envAfterCond = env' { labelCounter = labelCounter env' + 3 }
        let envForTrueLabel = envAfterCond {currentLabel = labelCounter env', lcse = Map.empty}
        (envAfterStmt1, stmt1Code) <- local (const envForTrueLabel) (generateStatement stmt1)
        let envForFalseLabel = envAfterStmt1 {currentLabel = labelCounter env' + 1, lcse = Map.empty}
        (envAfterStmt2, stmt2Code) <- local (const envForFalseLabel) (generateStatement stmt2)

        let (updatedEnv, phiCode) = Map.foldrWithKey (\ident locs (envAcc, acc) ->
                case (Map.lookup ident (varLocations envAfterCond), Map.lookup ident (varLocations envAfterStmt1)) of
                    (Just condLocs, Just stmt1Locs) -> do
                        let (lastRegCond, regTypeCond) = if null condLocs then ("undef", undefined) else last condLocs
                        let (lastRegStmt1, regTypeStmt1) = if null stmt1Locs then ("undef", undefined) else last stmt1Locs
                        let (lastRegStmt2, regTypeStmt2) = if null locs then ("undef", undefined) else last locs

                        if lastRegCond == "undef" || lastRegStmt1 == "undef" || lastRegStmt2 == "undef" then
                            (envAcc, acc)
                        else do
                            let newRegSuffix = Map.findWithDefault 0 ident (varCounter envAcc)
                            let newReg = "%" ++ onlyName ident ++ "_" ++ show newRegSuffix

                            let phiInstr = "  " ++ newReg ++ " = phi " ++ llvmType regTypeCond ++ "[" ++ lastRegStmt1 ++ ", %L" ++ show (currentLabel envAfterStmt1) ++ "], [" ++ lastRegStmt2 ++ ", %L" ++ show (currentLabel envAfterStmt2) ++ "]\n"

                            let updatedVarLocations = if null locs
                                                  then Map.insert ident [(newReg, regTypeCond)] (varLocations envAcc)
                                                  else Map.update (\locs -> Just (init locs ++ [(newReg, regTypeCond)])) ident (varLocations envAcc)

                            let updatedEnv = envAcc { varCounter = Map.insert ident (newRegSuffix + 1) (varCounter envAcc), varLocations = updatedVarLocations }

                            (updatedEnv, acc ++ phiInstr)
                    _ -> (envAcc, acc)  ) (envAfterStmt2, "") (varLocations envAfterStmt2)

        let code = condCode ++ jumpCode ++
                   " " ++ trueLabel ++ ":\n" ++ stmt1Code ++
                   "  br label %" ++ endLabel ++ "\n" ++
                   " " ++ falseLabel ++ ":\n" ++ stmt2Code ++ endJumpCode ++
                   " " ++ endLabel ++ ":\n" ++ phiCode
        let endEnv = updatedEnv { currentLabel = labelCounter env' + 2, lcse = Map.empty}
        return (endEnv, code)
    While _ cond stmt -> do
        env <- ask
        let bodyLabel = "L" ++ show (labelCounter env)
        let condLabel = "L" ++ show (labelCounter env + 1)
        let endLabel = "L" ++ show (labelCounter env + 2)
        
        let envWithLabels = env { labelCounter = labelCounter env + 3 }
        let envForCondLabel  = envWithLabels {currentLabel = labelCounter env + 1, lcse = Map.empty}
        
        let envWithNewRegs = envForCondLabel { 
                varLocations = Map.mapWithKey (\ident locs -> 
                let newLoc = case locs of
                        [] -> []
                        _  -> let (lastReg, regType) = last locs
                                  newRegSuffix = Map.findWithDefault 0 ident (varCounter envForCondLabel)
                                  newReg = "%" ++ onlyName ident ++ "_" ++ show newRegSuffix
                              in init locs ++ [(newReg, regType)]
                in newLoc
            ) (varLocations envForCondLabel),
            varCounter = Map.mapWithKey (\ident locs ->
                if null locs 
                then Map.findWithDefault 0 ident (varCounter envForCondLabel)
                else Map.findWithDefault 0 ident (varCounter envForCondLabel) + 1
            ) (varLocations envForCondLabel)
        }
        (env', condVal, condCode) <- local (const envWithNewRegs) (generateExprNoLit cond)
    

        let jumpToCond = "  br label %" ++ condLabel ++ "\n"
        let checkCondCode = condCode ++ "  br i1 " ++ condVal ++ ", label %" ++ bodyLabel ++ ", label %" ++ endLabel ++ "\n"

        let envForBodyLabel = env' {currentLabel = labelCounter env, lcse = Map.empty}
        (envAfterStmt, stmtCode) <- local (const envForBodyLabel) (generateStatement stmt)
        
        let phiCode = Map.foldrWithKey (\ident locs acc -> 
                        case (Map.lookup ident (varLocations env),
                              Map.lookup ident (varLocations envWithNewRegs),
                              Map.lookup ident (varLocations envAfterStmt)) of
                            (Just oldLocs, Just newLocs, Just stmtLocs) -> 
                                let (lastRegOld, regTypeOld) = if null oldLocs then ("undef", undefined) else last oldLocs
                                    (lastRegNew, _) = if null newLocs then ("undef", undefined) else last newLocs
                                    (lastRegStmt, _) = if null stmtLocs then ("undef", undefined) else last stmtLocs
                                in 
                                if lastRegOld /= "undef" && lastRegNew /= "undef" && lastRegStmt /= "undef" then
                                    let newReg = fst (last newLocs)
                                        phiInstr = "  " ++ newReg ++ " = phi " ++ llvmType regTypeOld ++ 
                                                   " [" ++ lastRegOld ++ ", %L" ++ show (currentLabel env) ++ "], " ++
                                                   "[" ++ lastRegStmt ++ ", %L" ++ show (currentLabel envAfterStmt) ++ "]\n"
                                    in acc ++ phiInstr
                                else acc
                            _ -> acc
                    ) "" (varLocations envAfterStmt)

        let code = jumpToCond ++
                   " " ++ bodyLabel ++ ":\n" ++ stmtCode ++ jumpToCond ++
                   " " ++ condLabel ++ ":\n" ++ phiCode ++ checkCondCode ++
                   " " ++ endLabel ++ ":\n"

        let endEnv = envAfterStmt {currentLabel = labelCounter env + 2, varLocations = varLocations env', lcse = Map.empty}
        return (endEnv, code)
    SExp _ expr -> do
        (env', exprCode) <- generateExpr expr
        return (env', exprCode)
        
-----------------------------------------------------------------------------------
-- Funkcje do obsługi łańcuchów znaków
-----------------------------------------------------------------------------------

addStringLiteral :: String -> Env -> (Env, String)
addStringLiteral val env =
    case Map.lookup val (stringLiterals env) of
        Just label -> (env, label)
        Nothing -> 
            let baseName = "str" ++ show (stringCounter env)
                finalEnv = env {
                    stringCounter = stringCounter env + 1,
                    stringLiterals = Map.insert val baseName (stringLiterals env)
                }
            in (finalEnv, baseName)

-----------------------------------------------------------------------------------
-- Funkcje generujące kod dla wyrażeń
-----------------------------------------------------------------------------------

compareTypes :: Type -> Type -> Bool
compareTypes (Int _) (Int _) = True
compareTypes (Str _) (Str _) = True
compareTypes (Bool _) (Bool _) = True
compareTypes (Void _) (Void _) = True
compareTypes (Fun _ retType1 argTypes1) (Fun _ retType2 argTypes2) =
    compareTypes retType1 retType2 && all (uncurry compareTypes) (zip argTypes1 argTypes2)
compareTypes _ _ = False

generateExprNoLit :: Expr -> Compiler (Env, String, String)
generateExprNoLit expr = case expr of
    ELitInt _ val -> do
        env <- ask
        return (env {resultReg = (0, Int Nothing)}, show val, "")
    ELitTrue _ -> do
        env <- ask
        return (env {resultReg = (0, Bool Nothing)}, "1", "")
    ELitFalse _ -> do
        env <- ask
        return (env {resultReg = (0, Bool Nothing)}, "0", "")
    EVar _ ident -> do
        env <- ask
        let maybeLoc = Map.lookup ident (varLocations env)
        case maybeLoc of
            Just locs | not (null locs) -> 
                let (reg, regType) = last locs
                in return (env {resultReg = (0, regType)}, reg, "")
            _ -> error $ "Variable " ++ onlyName ident ++ " not found in current environment"
    _ -> do
        env <- ask
        (newEnv, code) <- generateExpr expr
        let reg = "%r" ++ show (fst (resultReg newEnv))
        return (newEnv, reg, code)

generateExpr :: Expr -> Compiler (Env, String)
generateExpr expr = case expr of
    EVar _ ident -> do
        env <- ask
        case Map.lookup ident (varLocations env) of
            Just locs | not (null locs) -> do
                let (lastReg, varType) = last locs
                let reg = "%r" ++ show (regCounter env)
                let code = "  " ++ reg ++ " = " ++ lastReg ++ "\n"
                let newEnv = env {
                    regCounter = regCounter env + 1,
                    resultReg = (regCounter env, varType)
                }
                return (newEnv, code)
            _ -> error $ "Variable " ++ onlyName ident ++ " not found or has no registers."
    ELitInt _ val -> do
        env <- ask
        let reg = "%r" ++ show (regCounter env)
        let code = "  " ++ reg ++ " = add i32 0, " ++ show val ++ "\n"
        let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun env reg code (regCounter env) ("add", "0", (show val))
        let newEnv = lcseEnv {
            regCounter = regCounter env + 1,
            resultReg = (lcseNum, Int Nothing)
        }
        return (newEnv, lcseCode)
    ELitTrue _ -> do
        env <- ask
        let reg = "%r" ++ show (regCounter env)
        let code = "  " ++ reg ++ " = add i1 0, 1" ++ "\n"
        let newEnv = env {
            regCounter = regCounter env + 1,
            resultReg = (regCounter env, Bool Nothing)
        }
        return (newEnv, code)
    ELitFalse _ -> do
        env <- ask
        let reg = "%r" ++ show (regCounter env)
        let code = "  " ++ reg ++ " = add i1 0, 0" ++ "\n"
        let newEnv = env {
            regCounter = regCounter env + 1,
            resultReg = (regCounter env, Bool Nothing)
        }
        return (newEnv, code)
    EApp _ ident args -> do
        env <- ask
        (newEnv, argCodes, argRegs, argTypes) <- foldM (\(env', accCodes, accRegs, accTypes) arg -> do
            (env'', exprReg, exprCode) <- local (const env') (generateExprNoLit arg)
            return (env'', accCodes ++ [exprCode], accRegs ++ [exprReg], accTypes ++ [snd (resultReg env'')])) 
            (env, [], [], []) args

        let returnType = if (onlyName ident) `elem` ["printInt", "printString", "readInt", "readString", "error", "main"]
                         then funcEnv env Map.! ident
                         else funcEnv env Map.! (prefixFunctionName ident)
        let name = if (onlyName ident) `elem` ["printInt", "printString", "readInt", "readString", "error", "main"]
                   then ident
                   else prefixFunctionName ident
        let reg = if compareTypes returnType (Void Nothing)
                  then ""
                  else "%r" ++ show (regCounter newEnv)
              
        let code = if compareTypes returnType (Void Nothing) 
                   then "  call " ++ llvmType returnType ++ " @" ++ onlyName name ++ "(" ++
                        intercalate ", " (zipWith (\t r -> llvmType t ++ " " ++ r) argTypes argRegs) ++ ")" ++ "\n"
                   else "  " ++ reg ++ " = call " ++ llvmType returnType ++ " @" ++ onlyName name ++ "(" ++
                        intercalate ", " (zipWith (\t r -> llvmType t ++ " " ++ r) argTypes argRegs) ++ ")" ++ "\n"


        let finalEnv = if compareTypes returnType (Void Nothing)
                       then newEnv
                       else newEnv {
                           regCounter = regCounter newEnv + 1,
                           resultReg = (regCounter newEnv, returnType)
                       }
        return (finalEnv, concat (argCodes ++ [code]))
    EString _ val -> do
        env <- ask
        (newEnv, uniqueName) <- return (addStringLiteral val env)

        let reg = "%r" ++ show (regCounter newEnv)
        let code = "  " ++ reg ++ " = bitcast ["
                    ++ show (length val + 1) ++ " x i8]* @" ++ uniqueName
                    ++ " to i8*" ++ "\n"

        let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun newEnv reg code (regCounter newEnv) ("bitcast", uniqueName, "")

        let updatedEnv = lcseEnv {
                regCounter = regCounter newEnv + 1,
                resultReg = (lcseNum, Str Nothing)
        }
        return (updatedEnv, lcseCode)
    Neg _ expr -> do
        env <- ask
        (newEnv, exprVal, exprCode) <- generateExprNoLit expr
        let reg = "%r" ++ show (regCounter newEnv)
        let code = "  " ++ reg ++ " = sub i32 0, " ++ exprVal ++ "\n"
        
        let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun newEnv reg code (regCounter newEnv) ("sub", "0", exprVal)

        let updatedEnv = lcseEnv {
            regCounter = regCounter newEnv + 1,
            resultReg = (lcseNum, Int Nothing)
        }
        return (updatedEnv, exprCode ++ "\n" ++ lcseCode)
    Not _ expr -> do
        env <- ask
        (newEnv, exprVal, exprCode) <- generateExprNoLit expr
        let reg = "%r" ++ show (regCounter newEnv)
        let code = "  " ++ reg ++ " = xor i1 1, " ++ exprVal ++ "\n"
        
        let (lcseReg, lcseCode, lcseNum, lcseEnv) = lcseFun newEnv reg code (regCounter newEnv) ("xor", "1", exprVal)

        let updatedEnv = lcseEnv {
            regCounter = regCounter newEnv + 1,
            resultReg = (lcseNum, Bool Nothing)
        }
        return (updatedEnv, exprCode ++ "\n" ++ lcseCode)
    EMul _ expr1 op expr2 -> do
        env <- ask
        (newEnv1, expr1Val, expr1Code) <- generateExprNoLit expr1
        (newEnv2, expr2Val, expr2Code) <- local (const newEnv1) $ generateExprNoLit expr2

        let reg = "%r" ++ show (regCounter newEnv2)
        let code = case op of
                Times _ -> "  " ++ reg ++ " = mul i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                Div _   -> "  " ++ reg ++ " = sdiv i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                Mod _   -> "  " ++ reg ++ " = srem i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                
        let (lcseReg, lcseCode, lcseNum, lcseEnv) = case op of
                Times _ -> lcseFun newEnv2 reg code (regCounter newEnv2) ("mul", expr1Val, expr2Val)
                Div _   -> lcseFun newEnv2 reg code (regCounter newEnv2) ("sdiv", expr1Val, expr2Val)
                Mod _   -> lcseFun newEnv2 reg code (regCounter newEnv2) ("srem", expr1Val, expr2Val)

        let updatedEnv = lcseEnv {
            regCounter = regCounter newEnv2 + 1,
            resultReg = (lcseNum, Int Nothing)
        }

        return (updatedEnv, expr1Code ++ expr2Code ++ lcseCode)
    EAdd _ expr1 op expr2 -> do
        env <- ask

        (newEnv1, expr1Val, expr1Code) <- generateExprNoLit expr1
        (newEnv2, expr2Val, expr2Code) <- local (const newEnv1) $ generateExprNoLit expr2
        
        let (expr1Reg, expr1Type) = resultReg newEnv1
        let (expr2Reg, expr2Type) = resultReg newEnv2

        let reg = "%r" ++ show (regCounter newEnv2)
        let code = if (compareTypes expr1Type (Int Nothing)) && (compareTypes expr2Type (Int Nothing)) then
                case op of
                    Plus _ -> "  " ++ reg ++ " = add i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    Minus _ -> "  " ++ reg ++ " = sub i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
            else if (compareTypes expr1Type (Str Nothing)) || (compareTypes expr2Type (Str Nothing)) then
                "  " ++ reg ++ " = call i8* @concat(i8* " ++ expr1Val ++ ", i8* " ++ expr2Val ++ ")" ++ "\n"
            else
                error "Unsupported types for addition"
                
        let (lcseReg, lcseCode, lcseNum, lcseEnv) = if (compareTypes expr1Type (Int Nothing)) && (compareTypes expr2Type (Int Nothing)) then
                case op of
                    Plus _ -> lcseFun newEnv2 reg code (regCounter newEnv2) ("add", expr1Val, expr2Val)
                    Minus _ -> lcseFun newEnv2 reg code (regCounter newEnv2) ("sub", expr1Val, expr2Val)
            else if (compareTypes expr1Type (Str Nothing)) || (compareTypes expr2Type (Str Nothing)) then
                lcseFun newEnv2 reg code (regCounter newEnv2) ("concat", expr1Val, expr2Val)
            else
                error "Unsupported types for addition"

        let updatedEnv = lcseEnv {
            regCounter = regCounter newEnv2 + 1,
            resultReg = (lcseNum, if (compareTypes expr1Type (Int Nothing)) then Int Nothing else Str Nothing)
        }
        return (updatedEnv, expr1Code ++ expr2Code ++ lcseCode)
    ERel _ expr1 op expr2 -> do
        env <- ask

        (newEnv1, expr1Val, expr1Code) <- generateExprNoLit expr1
        (newEnv2, expr2Val, expr2Code) <- local (const newEnv1) $ generateExprNoLit expr2
        
        let (expr1Reg, expr1Type) = resultReg newEnv1
        let (expr2Reg, expr2Type) = resultReg newEnv2


        let reg = "%r" ++ show (regCounter newEnv2)
        let code = if (compareTypes expr1Type (Int Nothing)) && (compareTypes expr2Type (Int Nothing)) then
                case op of
                    LTH _ -> "  " ++ reg ++ " = icmp slt i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    LE _ -> "  " ++ reg ++ " = icmp sle i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    GTH _ -> "  " ++ reg ++ " = icmp sgt i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    GE _ -> "  " ++ reg ++ " = icmp sge i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    EQU _ -> "  " ++ reg ++ " = icmp eq i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    NE _ -> "  " ++ reg ++ " = icmp ne i32 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
            else if (compareTypes expr1Type (Bool Nothing)) && (compareTypes expr2Type (Bool Nothing)) then
                case op of
                    EQU _ -> "  " ++ reg ++ " = icmp eq i1 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
                    NE _ -> "  " ++ reg ++ " = icmp ne i1 " ++ expr1Val ++ ", " ++ expr2Val ++ "\n"
            else
                error "Unsupported types for relational operation"

        let updatedEnv = newEnv2 {
            regCounter = regCounter newEnv2 + 1,
            resultReg = (regCounter newEnv2, Bool Nothing)
        }
        return (updatedEnv, expr1Code ++ expr2Code ++ code)
    EAnd _ expr1 expr2 -> do
        env <- ask
        
        let trueLabel = "L" ++ show (labelCounter env)
        let setTrueLabel = "L" ++ show (labelCounter env + 1)
        let setFalseLabel = "L" ++ show (labelCounter env + 2)
        let endLabel = "L" ++ show (labelCounter env + 3)

        let envWithLabels = env { labelCounter = labelCounter env + 4 }

        (newEnv1, expr1Val, expr1Code) <- local (const envWithLabels) $ generateExprNoLit expr1
        
        let envForTrueLabel = newEnv1 {currentLabel = labelCounter env, lcse = Map.empty}
        (newEnv2, expr2Val, expr2Code) <- local (const envForTrueLabel) $ generateExprNoLit expr2

        let branchCode = 
              "  br i1 " ++ expr1Val ++ 
              ", label %" ++ trueLabel ++ 
              ", label %" ++ setFalseLabel ++ "\n"

        let setTrueCode = " " ++ setTrueLabel ++ ":\n" ++
                          "  br label %" ++ endLabel ++ "\n"

        let setFalseCode = " " ++ setFalseLabel ++ ":\n" ++
                           "  br label %" ++ endLabel ++ "\n"

        let phiRegNum = regCounter newEnv2
        let phiCode = "  %r" ++ show phiRegNum ++ " = phi i1 [ 0, %" ++ setFalseLabel ++ 
                      " ], [ 1, %" ++ setTrueLabel ++ " ]\n"

        let finalEnv = newEnv2 {
            regCounter = phiRegNum + 1,
            resultReg = (phiRegNum, Bool Nothing),
            currentLabel = labelCounter env + 3,
            lcse = Map.empty
        }

        let finalCode =
              expr1Code ++
              branchCode ++
              " " ++ trueLabel ++ ":\n" ++
              expr2Code ++
              "  br i1 " ++ expr2Val ++ 
              ", label %" ++ setTrueLabel ++ 
              ", label %" ++ setFalseLabel ++ "\n" ++
              setTrueCode ++
              setFalseCode ++
              " " ++ endLabel ++ ":\n" ++
              phiCode

        return (finalEnv, finalCode)
    EOr _ expr1 expr2 -> do
        env <- ask
        
        let falseLabel = "L" ++ show (labelCounter env)
        let setTrueLabel = "L" ++ show (labelCounter env + 1)
        let setFalseLabel = "L" ++ show (labelCounter env + 2)
        let endLabel = "L" ++ show (labelCounter env + 3)
        
        let envWithLabels = env { labelCounter = labelCounter env + 4 }

        (newEnv1, expr1Val, expr1Code) <- local (const envWithLabels) $ generateExprNoLit expr1
        
        let envForFalseLabel = newEnv1 {currentLabel = labelCounter env, lcse = Map.empty}
        (newEnv2, expr2Val, expr2Code) <- local (const newEnv1) $ generateExprNoLit expr2


        let branchCode = 
              "  br i1 " ++ expr1Val ++ 
              ", label %" ++ setTrueLabel ++ 
              ", label %" ++ falseLabel ++ "\n"

        let setTrueCode = " " ++ setTrueLabel ++ ":\n" ++
                          "  br label %" ++ endLabel ++ "\n"

        let setFalseCode = " " ++ setFalseLabel ++ ":\n" ++
                           "  br label %" ++ endLabel ++ "\n"

        let phiRegNum = regCounter newEnv2
        let phiCode = "  %r" ++ show phiRegNum ++ " = phi i1 [ 0, %" ++ setFalseLabel ++ 
                      " ], [ 1, %" ++ setTrueLabel ++ " ]\n"

        let finalEnv = newEnv2 {
            regCounter = phiRegNum + 1,
            resultReg = (phiRegNum, Bool Nothing),
            currentLabel = labelCounter env + 3,
            lcse = Map.empty
        }

        let finalCode =
              expr1Code ++
              branchCode ++
              " " ++ falseLabel ++ ":\n" ++ 
              expr2Code ++
              "  br i1 " ++ expr2Val ++ 
              ", label %" ++ setTrueLabel ++ 
              ", label %" ++ setFalseLabel ++ "\n" ++
              setTrueCode ++
              setFalseCode ++
              " " ++ endLabel ++ ":\n" ++
              phiCode

        return (finalEnv, finalCode)

-----------------------------------------------------------------------------------
-- Funkcja do LCSE
-----------------------------------------------------------------------------------

lcseFun :: Env -> String -> String -> Int -> (String, String, String) -> (String, String, Int, Env)
lcseFun env reg code numReg (s1, s2, s3) = 
    case Map.lookup (s1, s2, s3) (lcse env) of
        Just j -> 
            let oldReg = "%r" ++ show j
            in (oldReg, "", j, env)
        Nothing -> 
            let newEnv = env {
                    lcse = Map.insert (s1, s2, s3) numReg (lcse env)
                }
            in (reg, code, numReg, newEnv)
