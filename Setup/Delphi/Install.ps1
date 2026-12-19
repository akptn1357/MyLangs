[CmdletBinding()]
param(
    [ValidateSet('All','Win32','Win64')][string]$Platform = 'All',
    [ValidateSet('Release','Debug')][string]$Config = 'Release',
    [string]$BdsRoot,
    [string]$CommonDir,
    [switch]$SkipBuild
)
$ErrorActionPreference = 'Stop'
$root = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
. (Join-Path $PSScriptRoot 'Environment.ps1')
. (Join-Path $PSScriptRoot 'Paths.ps1')
if (Get-Process -Name bds -ErrorAction SilentlyContinue) { throw 'Kurulumdan once Delphi IDE pencerelerini kapatin.' }
$BdsRoot = Find-Delphi -BdsRoot $BdsRoot
$info = Get-MyLangsDelphiInfo $BdsRoot
$tag = $info.Tag
$studio = $info.Studio
$registry = "HKCU:\Software\Embarcadero\BDS\$studio"
if (-not (Test-Path -LiteralPath $registry)) { throw 'Once Delphi IDEyi bir kez acip kapatin.' }
if (-not $SkipBuild) { & (Join-Path $PSScriptRoot 'Build.ps1') -Platform $Platform -Config $Config -BdsRoot $BdsRoot }
if (-not $CommonDir) {
    $CommonDir = (Get-ItemProperty -LiteralPath "$registry\Environment Variables" -Name BDSCOMMONDIR -ErrorAction SilentlyContinue).BDSCOMMONDIR
    if (-not $CommonDir) { $CommonDir = Join-Path ([Environment]::GetFolderPath('CommonDocuments')) "Embarcadero\Studio\$studio" }
}
$CommonDir = [Environment]::ExpandEnvironmentVariables($CommonDir)
if ($CommonDir.Contains('$(')) { throw 'CommonDir icin tam bir klasor yolu belirtin.' }
$targets = if ($Platform -eq 'All') { @('Win32','Win64') } else { @($Platform) }
$packages = @('MyLangs_RT','MyLangs_DT')
# Validate every selected architecture before replacing any installed files.
foreach ($target in $targets) {
    $packages = @('MyLangs_RT','MyLangs_DT')
    if (-not (Test-Path -LiteralPath (Join-Path $BdsRoot "lib\$target\release\designide.dcp"))) { $packages = @('MyLangs_RT') }
    $bin = Join-Path $root "Bin\$tag\$target\$Config"
    $stamp = Get-Content -LiteralPath (Join-Path $bin 'build-complete.json') -Raw | ConvertFrom-Json
    if ($stamp.Compiler -ne $info.Compiler -or $stamp.Platform -ne $target -or $stamp.Config -ne $Config) { throw "Derleme kaydi uyusmuyor: $target / $Config" }
    $machine = if ($target -eq 'Win64') { 0x8664 } else { 0x014C }
    foreach ($name in $packages) {
        if ($name -notin $stamp.Packages -or (Get-MyLangsMachine (Join-Path $bin ($name+'.bpl'))) -ne $machine) {
            throw "Paket veya BPL mimarisi eksik/yanlis: $name / $target"
        }
    }
}
$backup = Join-Path $root ("Build\$tag\InstallBackup\"+(Get-Date -Format 'yyyyMMdd-HHmmss-fff'))
New-Item -ItemType Directory -Path $backup -Force | Out-Null
foreach ($target in $targets) {
    $packages = @('MyLangs_RT','MyLangs_DT')
    if (-not (Test-Path -LiteralPath (Join-Path $BdsRoot "lib\$target\release\designide.dcp"))) { $packages = @('MyLangs_RT') }
    $destination = Join-Path $CommonDir 'Bpl'
    $knownName = 'Known Packages'; $disabledName = 'Disabled Packages'
    if ($target -eq 'Win64') { $destination=Join-Path $destination 'Win64'; $knownName+=' x64'; $disabledName+=' x64' }
    foreach ($keyName in @($knownName,$disabledName,"Library\$target")) {
        if (Test-Path -LiteralPath "$registry\$keyName") {
            & reg.exe export "HKCU\Software\Embarcadero\BDS\$studio\$keyName" (Join-Path $backup ($keyName.Replace('\','-')+'.reg')) /y | Out-Null
            if ($LASTEXITCODE -ne 0) { throw "Kayit defteri yedeklenemedi: $keyName" }
        }
    }
    New-Item -ItemType Directory -Path $destination,(Join-Path $backup $target) -Force | Out-Null
    $machine = if ($target -eq 'Win64') { 0x8664 } else { 0x014C }
    foreach ($name in $packages) {
        $installed=Join-Path $destination ($name+'.bpl')
        if (Test-Path -LiteralPath $installed) { Copy-Item -LiteralPath $installed -Destination (Join-Path $backup $target) }
        Copy-Item -LiteralPath (Join-Path $root "Bin\$tag\$target\$Config\$name.bpl") -Destination $installed -Force
        if ((Get-MyLangsMachine $installed) -ne $machine) { throw "Kopyalanan BPL mimarisi yanlis: $installed" }
    }
    if ('MyLangs_DT' -in $packages) {
    foreach ($keyName in @($knownName,$disabledName)) {
        $key="$registry\$keyName"
        if (-not (Test-Path -LiteralPath $key)) { if ($keyName -eq $knownName) { New-Item -Path $key -Force | Out-Null }; continue }
        foreach ($entry in @((Get-Item -LiteralPath $key).Property)) {
            if ([IO.Path]::GetFileName($entry) -ieq 'MyLangs_DT.bpl') { Remove-ItemProperty -LiteralPath $key -Name $entry }
        }
    }
    $installed=Join-Path $destination 'MyLangs_DT.bpl'
    New-ItemProperty -LiteralPath "$registry\$knownName" -Name $installed -Value 'MyLangs Localization Component - Delphi' -PropertyType String -Force | Out-Null
    $registered=(Get-ItemProperty -LiteralPath "$registry\$knownName" -Name $installed).$installed
    if (-not $registered) { throw "IDE kaydi dogrulanamadi: $target" }
    }
    Add-MyLangsPaths -Root $root -Platform $target -Config $Config -StudioVersion $studio
    Write-Host "KURULUM DOGRULANDI: $target / $Config; $($packages -join ", ") yerlestirildi."
}
Write-Host "Yedek: $backup"
Write-Host 'Delphiyi acip MyComponents paletinde TMyLangs bilesenini kontrol edin.'
