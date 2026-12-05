<#
.SYNOPSIS
    Cross-platform build script in PowerShell.

.DESCRIPTION
    Powershell script that calls "npm run dist" on different OSes and
    architectures, and collect the resulting built binaries into "dist" folder.

.PARAMETER Default
    Put all OS and architecture combinations into the build list.

.PARAMETER Add
    Add specified OS and architecture combination into the build list.

.PARAMETER Remove
    Remove specified OS and architecture combination from the build list.

.INPUTS
    None. build_dist.ps1 does not take pipeline input.

.OUTPUTS
    None. build_dist.ps1 doesn't generate any output.

.EXAMPLE 
    PS> .\build_dist.ps1 -Default
    Build for all default OS and architecture combinations

.EXAMPLE 
    PS> .\build_dist.ps1 -Add "mac:x64:dmg", "linux:arm64:zip"
    Build for specific targets (macOS x64 and Linux arm64)

.EXAMPLE
    PS> .\build_dist.ps1 -Default -Remove "win:x64:zip"
    Build for all default targets except Windows x64
#>

param (
    [Parameter(Mandatory=$false)]
    [switch]$Default = $false,

    [Parameter(Mandatory=$false)]
    [ValidateSet("mac:x64:dmg", "mac:arm64:dmg", "linux:x64:zip", `
                 "linux:arm64:zip", "win:x64:zip", "win:arm64:zip")]
    [String[]]$Add = @(),

    [Parameter(Mandatory=$false)]
    [ValidateSet("mac:x64:dmg", "mac:arm64:dmg", "linux:x64:zip", `
                 "linux:arm64:zip", "win:x64:zip", "win:arm64:zip")]
    [String[]]$Remove = @()
)

$ErrorActionPreference = "Stop"
Set-StrictMode -Version Latest

# Create temp directory for files to be published
Remove-Item -Path "dist_tmp" -Force -Recurse -ErrorAction "SilentlyContinue"
New-Item -Path "dist_tmp" -ItemType "Directory" `
    -ErrorAction "SilentlyContinue" | Out-Null

# Parse target list
$DefaultTargets = @("mac:x64:dmg", "mac:arm64:dmg", "linux:x64:zip", `
                    "linux:arm64:zip", "win:x64:zip", "win:arm64:zip")
$BuildTargets = @()
if ($Default) {
    $BuildTargets = $DefaultTargets
}
foreach ($Target in $Add) {
    $BuildTargets = $BuildTargets | Where-Object { $_ -ne $Target}
    $BuildTargets = $($BuildTargets; @($Target))
}
foreach ($Target in $Remove) {
    $BuildTargets = $BuildTargets | Where-Object { $_ -ne $Target}
}

# Build for each OS/arch combination
foreach ($Target in $BuildTargets) {
    $TargetArray = $Target -split ':'
    $Os = $TargetArray[0]
    $Arch = $TargetArray[1]
    $Filetype = $TargetArray[2]

    # npm ci installs native USB bindings for the build host, which may not match this target.
    if ($Os -eq "win" -or $Os -eq "linux") {
        node scripts/prepare-usb-binding.js $Os $Arch
        if ($LASTEXITCODE -ne 0) {
            throw "Failed to prepare USB binding for $Os/$Arch"
        }
    }

    # TODO: This is a hack, this relies on `electron-builder` being the last
    # command in the package.json `dist` script
    npm run dist -- "--$Os" "--$Arch" "-p" "never"

    # $ErrorActionPreference does not apply to a native command, so a failed build has to be
    # caught here. Without this the script went on to look for an output that was never made,
    # and CI reported "Cannot find path ...\dist" instead of the reason above it - the release
    # audit refusing to ship, in v6.3.13's case.
    if ($LASTEXITCODE -ne 0) {
        Write-Host "npm run dist failed for target $Target (exit code $LASTEXITCODE); see the output above"
        exit $LASTEXITCODE
    }

    # Find the output file
    $DistPath = Get-ChildItem -Path "dist" -Force -Filter "*.zip" `
        | Select-Object -ExpandProperty FullName
    if (-not $(Test-Path -Path $DistPath)) {
        Write-Host "No output found for target $Target, skipping..."
        continue
    }

    # Construct new name in dist_tmp
    $TempPath = $DistPath -replace "dist","dist_tmp" -replace ".$Filetype","" `
        -replace "-$Arch","" -replace "-$Os",""
    $TempPath = "$TempPath-$Os-$Arch.$Filetype"

    # Move file
    Move-Item -Path $DistPath -Destination $TempPath
}

# Replace dist with dist_tmp
Remove-Item -Path "dist" -Recurse -Force -ErrorAction "SilentlyContinue"
Rename-Item -Path "dist_tmp" -NewName "dist"
