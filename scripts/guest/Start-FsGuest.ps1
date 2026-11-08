# Author: Carter Schonwald
# Native Windows QEMU; guest root is RAM, no host disks attached.
param(
    [Parameter(Mandatory = $true)][string]$DependencyRoot,
    [int]$SerialPort = 4445
)
$ErrorActionPreference = 'Stop'
$investigationRoot = (Resolve-Path -LiteralPath $DependencyRoot).Path
$qemu = Join-Path $investigationRoot 'tools\qemu-11.1.0\qemu-system-x86_64.exe'
$kernel = Join-Path $investigationRoot 'tools-downloads\vmlinuz-virt'
$initramfs = Join-Path $investigationRoot 'tools-downloads\initramfs-virt'
$evidenceRoot = Join-Path $PSScriptRoot '..\..\.generated\guest'
$null = New-Item -ItemType Directory -Path $evidenceRoot -Force
$serialLog = Join-Path $evidenceRoot ('guest-serial-' + (Get-Date -Format 'yyyyMMddTHHmmss') + '.log')
$bootArgs = 'console=ttyS0,115200 quiet ip=dhcp modules=loop,squashfs alpine_repo=https://dl-cdn.alpinelinux.org/alpine/v3.24/main modloop=https://dl-cdn.alpinelinux.org/alpine/v3.24/releases/x86_64/netboot/modloop-virt'
& $qemu -accel whpx -m 2048 -smp 2 -display none -monitor none `
    -chardev "socket,id=serial,host=127.0.0.1,port=$SerialPort,server=on,wait=off,logfile=$serialLog" `
    -serial 'chardev:serial' -nic 'user,model=virtio-net-pci' `
    -kernel $kernel -initrd $initramfs -append $bootArgs
exit $LASTEXITCODE
