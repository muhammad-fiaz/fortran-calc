#!/bin/bash
# fortran-calc build script for Linux/macOS
# Usage: ./build.sh

set -e

echo "Building fortran-calc..."

# Create bin directory
mkdir -p bin

# Compile
gfortran -O2 -Wall -Wextra -o bin/fcalc src/fcalc.f90

echo "Build successful!"
echo "Executable: bin/fcalc"
echo ""
echo "Run: ./bin/fcalc \"2 + 3\""
