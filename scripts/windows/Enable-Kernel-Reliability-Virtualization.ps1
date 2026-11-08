# Author: Carter Schonwald
# Enables the Windows virtualization substrate for the kernel reliability audit
# and filesystem upgrade evaluation. Does not reboot the host.
[CmdletBinding()]
param()
$ErrorActionPreference = 'Stop'
$features = @(
    'Microsoft-Hyper-V-All',
    'HypervisorPlatform',
    'VirtualMachinePlatform'
)
foreach ($feature in $features) {
    $state = Get-WindowsOptionalFeature -Online -FeatureName $feature
    if ($state.State -ne 'Enabled') {
        Enable-WindowsOptionalFeature -Online -FeatureName $feature -All -NoRestart
    }
}
& bcdedit.exe /set hypervisorlaunchtype auto
if ($LASTEXITCODE -ne 0) {
    throw "bcdedit failed with exit code $LASTEXITCODE"
}
Write-Host 'Windows virtualization features are enabled.'
Write-Host 'A restart is required. Firmware SVM Mode must also be enabled.'
