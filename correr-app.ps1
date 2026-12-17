# Lanza la app Shiny desde cualquier carpeta: va a la raíz del repo,
# asegura Rscript en el PATH de la sesión y ejecuta shiny::runApp('app').
# Uso:  .\correr-app.ps1      (o desde app\:  ..\correr-app.ps1)
$ErrorActionPreference = 'Stop'

$raiz = $PSScriptRoot
if (-not $raiz) { $raiz = (Get-Location).Path }
Set-Location -LiteralPath $raiz

if (-not (Get-Command Rscript -ErrorAction SilentlyContinue)) {
  $rbin = Get-ChildItem 'C:\Program Files\R' -Directory -ErrorAction SilentlyContinue |
    Sort-Object Name -Descending | Select-Object -First 1
  if (-not $rbin) {
    throw "No se encontró R en 'C:\Program Files\R'. Instálalo con: winget install --id RProject.R --exact"
  }
  $env:PATH = "$($rbin.FullName)\bin;" + $env:PATH
  Write-Host "Rscript añadido al PATH de esta sesión: $($rbin.FullName)\bin"
}

Write-Host "Iniciando Shiny desde $raiz (Ctrl+C para parar)..."
& Rscript -e "shiny::runApp('app')"
