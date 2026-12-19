[CmdletBinding()]
param(
    [ValidateSet('All','Win32','Win64')][string]$Platform = 'All',
    [ValidateSet('Release','Debug')][string]$Config = 'Release',
    [string]$BdsRoot
)
$ErrorActionPreference = 'Stop'
$root = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
. (Join-Path $PSScriptRoot 'Environment.ps1')
. (Join-Path $PSScriptRoot 'Paths.ps1')
$BdsRoot = Find-Delphi -BdsRoot $BdsRoot
$info = Get-MyLangsDelphiInfo $BdsRoot
$tag = $info.Tag
$studio = $info.Studio
Import-DelphiBuildEnvironment -RsvarsPath (Join-Path $BdsRoot 'bin\rsvars.bat')
$env:BDS = $BdsRoot
$msbuild = (Get-Command MSBuild.exe -ErrorAction Stop).Source
$targets = if ($Platform -eq 'All') { @('Win32','Win64') } else { @($Platform) }
$packages = @('MyLangs_RT','MyLangs_DT')
$logDir = Join-Path $root "Build\$tag\Logs"
New-Item -ItemType Directory -Path $logDir -Force | Out-Null
$count = 0
Write-Host "Delphi: $BdsRoot"
Write-Host "Derleme plani: $($targets -join ', '); $Config; platform basina 2 paket."
foreach ($target in $targets) {
    $packages = @('MyLangs_RT','MyLangs_DT')
    if (-not (Test-Path -LiteralPath (Join-Path $BdsRoot "lib\$target\release\designide.dcp"))) {
        $packages = @('MyLangs_RT')
        Write-Host "${target}: SDK tasarim destegi yok; runtime paketi uretilecek."
    }
    $bin = Join-Path $root "Bin\$tag\$target\$Config"
    $lib = Join-Path $root "Lib\$tag\$target\$Config"
    New-Item -ItemType Directory -Path $bin,$lib -Force | Out-Null
    $stamp = Join-Path $bin 'build-complete.json'
    if (Test-Path -LiteralPath $stamp) { Remove-Item -LiteralPath $stamp }
    $expectedMachine = if ($target -eq 'Win64') { 0x8664 } else { 0x014C }
    foreach ($name in $packages) {
        Write-Host "[$target/$Config] $name"
        $project = Join-Path $root ($name+'.dproj')
        [xml]$xml = [IO.File]::ReadAllText($project)
        if ($xml.Project.PropertyGroup[0].GenPackage -ne 'true' -or $xml.Project.PropertyGroup[0].GenDll -ne 'true') {
            throw "Paket proje ayarlari eksik: $project"
        }
        $log = Join-Path $logDir "$name-$target-$Config.log"
        # IDE builds use the shared BPL directory so runtime dependencies can load.
        # The command-line installer stages binaries privately before deployment.
        & $msbuild $project /t:Build "/p:Config=$Config;Platform=$target;DCC_BplOutput=$bin;DCC_ExeOutput=$bin;MyLangsVersion=$studio" /nologo /v:minimal /m:1 2>&1 | Tee-Object -FilePath $log
        if ($LASTEXITCODE -ne 0) { throw "Derleme basarisiz: $name / $target. Gunluk: $log" }
        foreach ($file in @((Join-Path $bin ($name+'.bpl')), (Join-Path $lib ($name+'.dcp')))) {
            if (-not (Test-Path -LiteralPath $file -PathType Leaf)) { throw "Cikti olusmadi: $file" }
        }
        if ((Get-MyLangsMachine -Path (Join-Path $bin ($name+'.bpl'))) -ne $expectedMachine) { throw "BPL mimarisi yanlis: $name / $target" }
        $count++
    }
    $units = @('MyLangsRT')
    if ('MyLangs_DT' -in $packages) { $units += @('uMyLangsDTRegister','uSettings','uLanguages','uTDBGrid_Helper','uDataManipulation','uMyLangsDesignSync') }
    foreach ($unit in $units) {
        if (-not (Test-Path -LiteralPath (Join-Path $lib ($unit+'.dcu')))) { throw "DCU eksik: $unit / $target" }
    }
    Get-ChildItem -LiteralPath $root -File | Where-Object { $_.Extension -in @('.res','.dfm') } | Copy-Item -Destination $lib -Force
    [pscustomobject]@{ Compiler=$info.Compiler; Platform=$target; Config=$Config; Packages=$packages; UTC=[DateTime]::UtcNow.ToString('o') } |
        ConvertTo-Json | Set-Content -LiteralPath $stamp -Encoding UTF8
}
if ($count -lt $targets.Count) { throw 'Derleme eksik tamamlandi.' }
Write-Host "DERLEME DOGRULANDI: $count paket/platform; BPL, DCP, DCU ve mimariler kontrol edildi."
