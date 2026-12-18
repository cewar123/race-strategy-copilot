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

$renvLib = Get-ChildItem (Join-Path $raiz 'renv\library\windows') -Directory -ErrorAction SilentlyContinue |
  ForEach-Object { Get-ChildItem $_.FullName -Directory -ErrorAction SilentlyContinue } |
  Sort-Object FullName -Descending | Select-Object -First 1
$userLib = Join-Path $env:LOCALAPPDATA 'R\win-library\4.6'
if ($renvLib -and (Test-Path (Join-Path $renvLib.FullName 'shiny'))) {
  $env:RENV_CONFIG_AUTOLOADER_ENABLED = 'FALSE'
  $env:R_LIBS_USER = "$($renvLib.FullName);$userLib"
} elseif (Test-Path (Join-Path $userLib 'shiny')) {
  $env:RENV_CONFIG_AUTOLOADER_ENABLED = 'FALSE'
  $env:R_LIBS_USER = $userLib
}

Write-Host "Iniciando Shiny desde $raiz (Ctrl+C para parar)..."
& Rscript --no-init-file -e "shiny::runApp('app', launch.browser = TRUE)"
