module Main where

import System.Environment (getArgs, getProgName)
import System.IO (stderr, hPutStrLn)
import System.Exit (exitSuccess, exitFailure)
import System.FilePath (takeDirectory, replaceExtension, takeBaseName)
import System.Directory (createDirectoryIfMissing)
import qualified Data.Map as Map
import TypeChecker
import Compiler
import AbsLatte
import LexLatte
import ParLatte
import ErrM

processFile :: FilePath -> IO ()
processFile file = do
    contents <- readFile file
    case pProgram (myLexer contents) of
        Ok tree -> do
            case checkProgram tree of
                Right _ -> do
                    let llvmFile = replaceExtension file "ll"
                    let bcFile = replaceExtension file "bc"
                    let outputDir = takeDirectory llvmFile
                    createDirectoryIfMissing True outputDir
                    generateLLVM tree llvmFile
                    generateBitcode llvmFile bcFile
                    hPutStrLn stderr "OK\n"
                    exitSuccess
                Left err -> do
                    hPutStrLn stderr $ "ERROR\n(typechecking error)\n" ++ show err
                    exitFailure
        Bad err -> do
            hPutStrLn stderr $ "ERROR\n(parsing error)\n" ++ err
            exitFailure

main :: IO ()
main = do
    args <- getArgs
    progName <- takeBaseName <$> getProgName
    case args of
        [file] -> do
            processFile file
        _ -> do
            case progName of
                "latc" -> hPutStrLn stderr "Usage: latc <file_to_be_compiled>"
                "latc_llvm" -> hPutStrLn stderr "Usage: latc_llvm <file_to_be_compiled>"
                _           -> hPutStrLn stderr "Invalid program name"
            exitFailure

