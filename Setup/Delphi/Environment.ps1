function Get-MyLangsDelphiInfo {
    param([Parameter(Mandatory=$true)][string]$BdsRoot)
    $root=[IO.Path]::GetFullPath($BdsRoot.TrimEnd('\'))
    foreach($name in @('bin\dcc32.exe','bin\dcc64.exe','bin64\dcc64.exe')) {
        $file=Get-Item -LiteralPath (Join-Path $root $name) -ErrorAction SilentlyContinue
        if(-not $file) { continue }
        $major=$file.VersionInfo.FileMajorPart
        $studio=switch($major) { 29 {'23.0'} 36 {'23.0'} 37 {'37.0'} default {''} }
        if(-not $studio) { throw "CMD kurulumu icin desteklenen derleyiciler: Delphi 12 ve 13. Bulunan: $major" }
        return [pscustomobject]@{Root=$root; Studio=$studio; Compiler=$(if($studio -eq '23.0'){'36.0'}else{'37.0'}); Tag="Studio$studio"}
    }
    throw "Delphi derleyicisi bulunamadi: $root"
}

function Find-Delphi {
    param([string]$BdsRoot)
    if($BdsRoot) { return (Get-MyLangsDelphiInfo $BdsRoot).Root }
    if($env:BDS) {
        try { return (Get-MyLangsDelphiInfo $env:BDS).Root } catch { }
    }
    $found=@()
    foreach($version in @('23.0','37.0')) {
        foreach($prefix in @('HKCU:\Software\Embarcadero\BDS',
          'HKLM:\SOFTWARE\WOW6432Node\Embarcadero\BDS','HKLM:\SOFTWARE\Embarcadero\BDS')) {
            $value=Get-ItemProperty -LiteralPath "$prefix\$version" -ErrorAction SilentlyContinue
            if($value.RootDir) { $found += $value.RootDir }
        }
        foreach($base in @(${env:ProgramFiles(x86)},$env:ProgramFiles)) {
            if($base) {
                $path=Join-Path $base "Embarcadero\Studio\$version"
                if(Test-Path -LiteralPath $path) { $found += $path }
            }
        }
    }
    $valid=@($found | ForEach-Object {
        try { (Get-MyLangsDelphiInfo $_).Root } catch { }
    } | Sort-Object -Unique)
    if($valid.Count -eq 1) { return $valid[0] }
    if($valid.Count -gt 1) { throw ("Birden fazla Delphi bulundu. _Install.cmd -BdsRoot ile secin:`n"+($valid -join "`n")) }
    throw 'Delphi 12/13 bulunamadi. -BdsRoot ile kurulum klasorunu belirtin.'
}

function Import-DelphiBuildEnvironment {
    param([Parameter(Mandatory=$true)][string]$RsvarsPath)

    if (-not (Test-Path -LiteralPath $RsvarsPath -PathType Leaf)) {
        throw "rsvars.bat bulunamadi: $RsvarsPath"
    }
    # Pass raw arguments to cmd.exe. PowerShell 5.1 rewrites nested quotes
    # when invoking cmd.exe with &, breaking paths such as Program Files (x86).
    $start = New-Object System.Diagnostics.ProcessStartInfo
    $start.FileName = $env:ComSpec
    $start.Arguments = '/d /s /c "call "%UNIDAC_RSVARS%" >nul && set"'
    $start.EnvironmentVariables['UNIDAC_RSVARS'] = $RsvarsPath
    $start.UseShellExecute = $false
    $start.CreateNoWindow = $true
    $start.RedirectStandardOutput = $true
    $start.RedirectStandardError = $true
    $process = New-Object System.Diagnostics.Process
    $process.StartInfo = $start
    try {
        $null = $process.Start()
        $outputTask = $process.StandardOutput.ReadToEndAsync()
        $errorTask = $process.StandardError.ReadToEndAsync()
        $process.WaitForExit()
        $output = $outputTask.GetAwaiter().GetResult()
        $errorText = $errorTask.GetAwaiter().GetResult()
        if ($process.ExitCode -ne 0) {
            throw "rsvars.bat basarisiz oldu (kod $($process.ExitCode)): $errorText"
        }
        foreach ($line in ($output -split '\r?\n')) {
            if ($line -match '^([^=]+)=(.*)$' -and $matches[1] -ne 'UNIDAC_RSVARS') {
                [Environment]::SetEnvironmentVariable($matches[1], $matches[2], 'Process')
            }
        }
    } finally {
        $process.Dispose()
    }
}

