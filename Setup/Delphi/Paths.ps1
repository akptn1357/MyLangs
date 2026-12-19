function Merge-MyLangsPaths {
    param([AllowNull()][string]$Existing, [string[]]$Paths)
    $result = $Existing
    $seen = New-Object 'System.Collections.Generic.HashSet[string]' ([StringComparer]::OrdinalIgnoreCase)
    foreach ($path in @($Existing -split ';')) {
        if ($path) { $null = $seen.Add($path.Trim().Trim('"').Replace('/', '\').TrimEnd('\')) }
    }
    foreach ($path in $Paths) {
        if ($path -and $seen.Add($path.Trim().Trim('"').Replace('/', '\').TrimEnd('\'))) {
            if ($result -and -not $result.EndsWith(';')) { $result += ';' }
            $result += $path
        }
    }
    return $result
}

function Get-MyLangsMachine {
    param([string]$Path)
    $stream = [IO.File]::OpenRead($Path)
    try {
        $reader = New-Object IO.BinaryReader($stream)
        if ($reader.ReadUInt16() -ne 0x5A4D) { throw "Gecersiz dosya: $Path" }
        $stream.Position = 0x3C
        $stream.Position = $reader.ReadInt32()
        if ($reader.ReadUInt32() -ne 0x4550) { throw "PE imzasi bulunamadi: $Path" }
        return $reader.ReadUInt16()
    } finally { $stream.Dispose() }
}

function Add-MyLangsPaths {
    param([string]$Root, [string]$Platform, [string]$Config, [Parameter(Mandatory=$true)][string]$StudioVersion)
    $key = "HKCU:\Software\Embarcadero\BDS\$StudioVersion\Library\$Platform"
    if (-not (Test-Path -LiteralPath $key)) { New-Item -Path $key -Force | Out-Null }
    $settings = @{
        'Search Path' = @(Join-Path $Root "Lib\Studio$StudioVersion\$Platform\$Config")
        'Browsing Path' = @($Root)
    }
    foreach ($name in $settings.Keys) {
        $old = (Get-ItemProperty -LiteralPath $key -Name $name -ErrorAction SilentlyContinue).$name
        if ($name -eq 'Search Path') {
            # Prefer this architecture/configuration over old DCUs in source folders.
            $value = Merge-MyLangsPaths -Existing ($settings[$name] -join ';') -Paths @($old -split ';')
        } else {
            $value = Merge-MyLangsPaths -Existing $old -Paths $settings[$name]
        }
        New-ItemProperty -LiteralPath $key -Name $name -Value $value -PropertyType String -Force | Out-Null
    }
}
