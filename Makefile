.PHONY: all clean

SRC_DIR = src
EXEC_LLVM = latc_llvm
EXEC = latc

all: $(EXEC_LLVM) $(EXEC)

$(EXEC_LLVM): $(SRC_DIR)/Main.hs $(SRC_DIR)/TypeChecker.hs $(SRC_DIR)/Compiler.hs
	ghc --make -i$(SRC_DIR) $(SRC_DIR)/Main.hs -o $(EXEC_LLVM) -package mtl

$(EXEC): $(SRC_DIR)/Main.hs $(SRC_DIR)/TypeChecker.hs $(SRC_DIR)/Compiler.hs
	ghc --make -i$(SRC_DIR) $(SRC_DIR)/Main.hs -o $(EXEC) -package mtl

clean:
	rm -f $(EXEC_LLVM) $(EXEC) $(SRC_DIR)/*.o $(SRC_DIR)/*.hi

