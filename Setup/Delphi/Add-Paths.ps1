[CmdletBinding(SupportsShouldProcess=$true)]
param(
    [ValidateSet('All','Win32','Win64')][string]$Platform='All',
    [ValidateSet('Release','Debug')][string]$Config='Release',
    [string]$BdsRoot
)
$ErrorActionPreference='Stop'
$root=[IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
. (Join-Path $PSScriptRoot 'Paths.ps1')
. (Join-Path $PSScriptRoot 'Environment.ps1')
$info=Get-MyLangsDelphiInfo (Find-Delphi $BdsRoot)
$studio=$info.Studio
$registry="HKCU:\Software\Embarcadero\BDS\$studio"
if (-not $WhatIfPreference) {
    if (-not (Test-Path -LiteralPath $registry)) { throw 'Once Delphi IDEyi bir kez acip kapatin.' }
    if (Get-Process -Name bds -ErrorAction SilentlyContinue) { throw 'Yollari ayarlamadan once Delphi IDEyi kapatin.' }
}
$targets=if($Platform -eq 'All') { @('Win32','Win64') } else { @($Platform) }
foreach($target in $targets) {
    $path=Join-Path $root "Lib\Studio$studio\$target\$Config"
    if($PSCmdlet.ShouldProcess("$target Library Path: $path",'MyLangs yollarini ekle')) {
        $backup=Join-Path $root ("Build\Studio$studio\PathBackup\"+(Get-Date -Format 'yyyyMMdd-HHmmss-fff'))
        New-Item -ItemType Directory -Path $backup -Force | Out-Null
        if(Test-Path -LiteralPath "$registry\Library\$target") {
            & reg.exe export "HKCU\Software\Embarcadero\BDS\$studio\Library\$target" (Join-Path $backup "$target.reg") /y | Out-Null
            if($LASTEXITCODE -ne 0) { throw 'Library Path yedeklenemedi.' }
        }
        Add-MyLangsPaths -Root $root -Platform $target -Config $Config -StudioVersion $studio
        Write-Host "Eklendi: $path"
    }
}
