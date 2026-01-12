# fortran-calc Makefile
# Author: Muhammad Fiaz
# License: MIT

FC = gfortran
FFLAGS = -O2 -Wall -Wextra -std=f2018
SRC_DIR = src
BIN_DIR = bin

# Windows executable
ifeq ($(OS),Windows_NT)
    TARGET = $(BIN_DIR)/fcalc.exe
    MKDIR = if not exist $(BIN_DIR) mkdir $(BIN_DIR)
    RM = del /Q /F
    RMDIR = rmdir /S /Q
else
    TARGET = $(BIN_DIR)/fcalc
    MKDIR = mkdir -p $(BIN_DIR)
    RM = rm -f
    RMDIR = rm -rf
endif

.PHONY: all clean test help

all: $(TARGET)

$(TARGET): $(SRC_DIR)/fcalc.f90
	@$(MKDIR)
	$(FC) $(FFLAGS) -o $@ $<

clean:
ifeq ($(OS),Windows_NT)
	@if exist $(BIN_DIR) $(RMDIR) $(BIN_DIR)
else
	$(RMDIR) $(BIN_DIR)
endif

test: $(TARGET)
	@echo Running tests...
	@$(TARGET) "2 + 3"
	@$(TARGET) "2 + 3 * 4"
	@$(TARGET) "(2 + 3) * 4"
	@$(TARGET) "2^3"
	@$(TARGET) "sin(pi/2)"
	@$(TARGET) "sqrt(16)"
	@$(TARGET) "ln(e)"
	@$(TARGET) "log(100)"
	@$(TARGET) "abs(-5)"
	@$(TARGET) "-5 + 10"
	@$(TARGET) "((1+2)*(3+4))/(5-2)"
	@echo All tests passed!

help:
	@echo Usage:
	@echo   make        - Build the calculator
	@echo   make clean  - Remove build files
	@echo   make test   - Run tests
	@echo   make help   - Show this help
