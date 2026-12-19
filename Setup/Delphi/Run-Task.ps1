[CmdletBinding()]
param(
    [Parameter(Mandatory=$true)][ValidateSet('Build','Install')][string]$Task,
    [ValidateSet('All','Win32','Win64')][string]$Platform='All',
    [ValidateSet('Release','Debug')][string]$Config='Release',
    [string]$BdsRoot,
    [string]$CommonDir,
    [switch]$SkipBuild
)
$ErrorActionPreference='Stop'
$root=[IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
$started=$false; $status=1
try {
    $dir=Join-Path $root 'Build\Setup\Logs'
    New-Item -ItemType Directory -Path $dir -Force | Out-Null
    $log=Join-Path $dir ($Task+'-last-run.log')
    Start-Transcript -LiteralPath $log -Force | Out-Null
    $started=$true
    Write-Host "MyLangs - Delphi / $Task / $Platform / $Config"
    Write-Host 'Paket surumu: universal (SDK ve mimari ayri)'
    Write-Host "Gunluk: $log"
    $parameters=@{Platform=$Platform; Config=$Config}
    if($BdsRoot) { $parameters.BdsRoot=$BdsRoot }
    if($Task -eq 'Install') {
        if($CommonDir) { $parameters.CommonDir=$CommonDir }
        if($SkipBuild) { $parameters.SkipBuild=$true }
    } elseif($CommonDir -or $SkipBuild) { throw '-CommonDir ve -SkipBuild yalnizca kurulum icindir.' }
    & (Join-Path $PSScriptRoot ($Task+'.ps1')) @parameters
    $status=0
    Write-Host 'ISLEM BASARIYLA TAMAMLANDI.' -ForegroundColor Green
} catch {
    Write-Host ('HATA: '+$_.Exception.Message) -ForegroundColor Red
    Write-Host $_.ScriptStackTrace
    if($log) { Write-Host "Gunluk: $log" }
} finally { if($started) { Stop-Transcript | Out-Null } }
exit $status
