# fortran-calc
<a href="https://github.com/sponsors/muhammad-fiaz"><img src="https://img.shields.io/badge/GitHub%20Sponsors-Sponsor-181717?logo=github" alt="GitHub Sponsors"></a>

A command-line mathematical expression evaluator written in modern Fortran.

## Prerequisites

### Windows (MSYS2)

1. **Install MSYS2**
 - Download from [msys2.org](https://www.msys2.org/)
 - Run the installer and follow the setup

2. **Install gfortran**

 Open MSYS2 MINGW64 terminal and run:
 ```bash
 pacman -S mingw-w64-x86_64-gcc-fortran
 ```

3. **Add to PATH**

 Add the MSYS2 bin folder to your Windows PATH environment variable:
 ```
 C:\msys64\mingw64\bin
 ```
 (Adjust if you installed MSYS2 to a different location)

4. **Verify installation**

 Open a **new** Command Prompt or PowerShell and run:
 ```bash
 gfortran --version
 ```

 You should see output like:
 ```
 GNU Fortran (Rev9, Built by MSYS2 project) 15.x.x
 Copyright (C) 2025 Free Software Foundation, Inc.
 ```

### Linux

```bash
# Ubuntu/Debian
sudo apt install gfortran make

# Fedora
sudo dnf install gcc-gfortran make

# Arch
sudo pacman -S gcc-fortran make
```

### macOS

```bash
brew install gcc make
```

## Installation

```bash
git clone https://github.com/muhammad-fiaz/fortran-calc.git
cd fortran-calc
```

### Building

#### Windows (PowerShell)

```powershell
.\build.ps1
```

Or manually:
```powershell
mkdir bin
gfortran -O2 -Wall -o bin/fcalc.exe src/fcalc.f90
```

#### Linux/macOS

```bash
chmod +x build.sh
./build.sh
```

Or using Make:
```bash
make
```

Or manually:
```bash
mkdir -p bin
gfortran -O2 -Wall -o bin/fcalc src/fcalc.f90
```

## Usage

```bash
# Basic arithmetic
fcalc "2 + 3"           # Output: 5
fcalc "2 + 3 * 4"       # Output: 14 (multiplication first)
fcalc "(2 + 3) * 4"     # Output: 20 (parentheses first)

# Exponentiation
fcalc "2^3"             # Output: 8
fcalc "2^3^2"           # Output: 512 (right-associative: 2^(3^2))

# Functions
fcalc "sin(pi/2)"       # Output: 1
fcalc "cos(0)"          # Output: 1
fcalc "tan(pi/4)"       # Output: 1
fcalc "sqrt(16)"        # Output: 4
fcalc "ln(e)"           # Output: 1
fcalc "log(100)"        # Output: 2
fcalc "exp(1)"          # Output: 2.718...
fcalc "abs(-5)"         # Output: 5

# Constants
fcalc "2 * pi"          # Output: 6.283...
fcalc "e^2"             # Output: 7.389...

# Complex expressions
fcalc "((1+2)*(3+4))/(5-2)"           # Output: 7
fcalc "sqrt(3^2 + 4^2)"               # Output: 5
fcalc "sin(pi/4)^2 + cos(pi/4)^2"     # Output: 1

# Unary minus
fcalc "-5 + 10"         # Output: 5

# Verbose mode
fcalc --verbose "2 + 3"

# Help
fcalc --help
```

## Supported Features

| Type | Values |
|------|--------|
| **Operators** | `+` `-` `*` `/` `^` |
| **Functions** | `sin` `cos` `tan` `log` `ln` `sqrt` `exp` `abs` |
| **Constants** | `pi` `e` |

### Operator Precedence

| Precedence | Operators | Associativity |
|------------|-----------|---------------|
| Highest | `^` | Right |
| Medium | `*` `/` | Left |
| Lowest | `+` `-` | Left |

## VS Code Setup

This project includes VS Code configuration:

1. Open the project folder in VS Code
2. VS Code will prompt to install the recommended Fortran extension
3. Build: Press `Ctrl+Shift+B`
4. Run Task: `Ctrl+Shift+P` → "Run Task" → "Run fcalc"

## Running Tests

### Linux/macOS
```bash
make test
```

### Windows
```powershell
.\bin\fcalc.exe "2 + 3"
.\bin\fcalc.exe "(1+2)*2"
.\bin\fcalc.exe "sin(pi/2)"
```

## License

MIT License - see [LICENSE](LICENSE)

## Support

If this project helps you, support its development through [GitHub Sponsors](https://github.com/sponsors/muhammad-fiaz).
