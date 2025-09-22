# README

## Project Description

The project includes the front-end (syntax and semantic analysis) and the back-end (LLVM code generation) of a compiler for the base Latte language.  
The description of the Latte language can be found here (in Polish): [https://www.mimuw.edu.pl/~ben/Zajecia/Mrj2024/Latte/](https://www.mimuw.edu.pl/~ben/Zajecia/Mrj2024/Latte/)  
The assignment specification can be found here (in Polish): [https://www.mimuw.edu.pl/~ben/Zajecia/Mrj2024/latte.html](https://www.mimuw.edu.pl/~ben/Zajecia/Mrj2024/latte.html)  
The grammar of the language is defined in the file `src/Latte.cf`.  

## Scope

The implemented compiler provides a front-end and an LLVM back-end. The base version has been extended with:  

- replacing the use of `alloca` with the use of registers and `phi`
- adding the LCSE optimization (local common subexpression elimination)  

## Directory Structure

At the root of the project you will find:  

- `src` – directory containing the source files of the project
- `lib` – directory containing `runtime.c`, `runtime.ll`, and `runtime.bc`, which provide predefined functions and the helper function `concat`  
- `Makefile`
- `README.md` 

## Compilation

The program can be compiled using the `make` command, executed in the directory containing the `Makefile`.  
After building the compiler, the root directory will contain two executables named `latc` and `latc_llvm` (both have the same functionality).  

## Running

Executing ./latc foo/bar/baz.lat or ./latc_llvm foo/bar/baz.lat for a valid input program baz.lat performs syntax and semantic analysis, prints the relevant information to the output, and then, if the typechecker accepts the program, the compiler generates the files baz.ll (LLVM code) and baz.bc (LLVM bitcode executable with lli) in the foo/bar directory. The compiler terminates with an appropriate exit code (0 or 1) depending on the result of the typechecker.
