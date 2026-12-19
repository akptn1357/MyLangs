param(
    [string]$BdsRoot,
    [ValidateSet('All','Win32','Win64')][string]$Platform = 'All'
)
$ErrorActionPreference = 'Stop'
$root = Split-Path -Parent $PSScriptRoot
. (Join-Path $root 'Setup\Delphi\Environment.ps1')
if (-not $BdsRoot) { $BdsRoot = Find-Delphi }
$BdsRoot = [IO.Path]::GetFullPath($BdsRoot)
Import-DelphiBuildEnvironment (Join-Path $BdsRoot 'bin\rsvars.bat')
$targets = if ($Platform -eq 'All') { @('Win32','Win64') } else { @($Platform) }
Push-Location $PSScriptRoot
try {
    foreach ($target in $targets) {
        $compilerName = if ($target -eq 'Win32') { 'dcc32.exe' } else { 'dcc64.exe' }
        $compiler = Join-Path $BdsRoot ('bin\' + $compilerName)
        if (-not (Test-Path -LiteralPath $compiler)) {
            $compiler = Join-Path $BdsRoot ('bin64\' + $compilerName)
        }
        foreach ($test in @('RuntimeTests','DataTests','EditorTests','DemoTests','NotificationTests')) {
            $out = Join-Path $root "Build\Tests\$target\$test"
            New-Item -ItemType Directory -Path $out -Force | Out-Null
            $search = $root + ';' + (Join-Path $BdsRoot "lib\$target\release")
            if ($test -in @('DataTests','EditorTests','NotificationTests')) { $search = (Join-Path $PSScriptRoot 'Stubs') + ';' + $search }
            if ($test -eq 'DemoTests') { $search = (Join-Path $root 'Demo') + ';' + $search }
            $arguments = @('-B', '-Q', '-$R+', '-$Q+',
                '-NSSystem;System.Win;Winapi;Data;Data.Win;Vcl;Vcl.Imaging',
                "-U$search", "-I$root", "-R$root", "-N0$out", "-E$out", "$test.dpr")
            $log = Join-Path $out 'compile.log'
            & $compiler @arguments 2>&1 | Tee-Object -FilePath $log
            if ($LASTEXITCODE -ne 0) { throw "$target $test compile failed. $log" }
            & (Join-Path $out ($test + '.exe')) 2>&1 | Tee-Object -FilePath (Join-Path $out 'result.log')
            if ($LASTEXITCODE -ne 0) { throw "$target $test failed." }
        }
    }
} finally {
    Pop-Location
}
Write-Output 'All requested regression tests passed.'
