# fortran-calc build script for Windows PowerShell
# Usage: .\build.ps1

$ErrorActionPreference = "Stop"

Write-Host "Building fortran-calc..." -ForegroundColor Cyan

# Create bin directory
if (-not (Test-Path "bin")) {
    New-Item -ItemType Directory -Path "bin" | Out-Null
}

# Compile
gfortran -O2 -Wall -Wextra -std=f2018 -o bin/fcalc.exe src/fcalc.f90

if ($LASTEXITCODE -eq 0) {
    Write-Host "Build successful!" -ForegroundColor Green
    Write-Host "Executable: bin\fcalc.exe" -ForegroundColor Green
    Write-Host ""
    Write-Host "Run: .\bin\fcalc.exe ""2 + 3""" -ForegroundColor Yellow
} else {
    Write-Host "Build failed!" -ForegroundColor Red
    exit 1
}
