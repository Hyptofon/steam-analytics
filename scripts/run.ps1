<#
.SYNOPSIS
  Windows PowerShell launcher для проєкту STEAM ANALYTICS.
.DESCRIPTION
  Автоматично знаходить Rscript.exe (навіть якщо R не додано в PATH), встановлює UTF-8
  і передає аргументи в scripts/steam_analytics.R або явно вибраний скрипт перевірки.
.EXAMPLE
  .\scripts\run.ps1 --stage=doctor
  .\scripts\run.ps1 --stage=probe
  .\scripts\run.ps1 --stage=collect --max-minutes=240
  .\scripts\run.ps1 --stage=analyze
#>
[CmdletBinding(PositionalBinding = $false)]
param(
  [ValidateSet("steam_analytics.R", "verify_snapshot.R", "verify_empirical_results.R", "execute_notebooks.R")]
  [string]$Script = "steam_analytics.R",

  [Parameter(ValueFromRemainingArguments = $true)]
  [string[]]$PassThruArgs
)

$ErrorActionPreference = "Stop"
[Console]::OutputEncoding = [System.Text.Encoding]::UTF8

$ProjectRoot = Split-Path -Parent $PSScriptRoot
Set-Location $ProjectRoot

function Find-Rscript {
  $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($cmd) { return $cmd.Source }

  $regPaths = @(
    "HKLM:\SOFTWARE\R-core\R",
    "HKLM:\SOFTWARE\R-core\R64",
    "HKCU:\SOFTWARE\R-core\R"
  )
  $candidates = @()
  foreach ($rp in $regPaths) {
    if (Test-Path $rp) {
      $ip = (Get-ItemProperty $rp -ErrorAction SilentlyContinue).InstallPath
      if ($ip) {
        $exe = Join-Path $ip "bin\Rscript.exe"
        if (Test-Path $exe) { $candidates += $exe }
      }
    }
  }
  foreach ($base in @("C:\Program Files\R", "D:\Program Files\R")) {
    if (Test-Path $base) {
      Get-ChildItem $base -Directory -ErrorAction SilentlyContinue | Sort-Object Name -Descending | ForEach-Object {
        $exe = Join-Path $_.FullName "bin\Rscript.exe"
        if (Test-Path $exe) { $candidates += $exe }
      }
    }
  }
  $candidates = @($candidates | Select-Object -Unique)
  if ($candidates.Count -gt 0) { return $candidates[0] }
  return $null
}

$Rscript = Find-Rscript
if (-not $Rscript) {
  Write-Error "Не знайдено Rscript.exe. Встановіть R >= 4.2 або додайте каталог R\bin до PATH."
  exit 1
}

if ($Script -eq "steam_analytics.R" -and (-not $PassThruArgs -or $PassThruArgs.Count -eq 0)) {
  $PassThruArgs = @("--stage=doctor")
}

& $Rscript (Join-Path $PSScriptRoot $Script) @PassThruArgs
exit $LASTEXITCODE
