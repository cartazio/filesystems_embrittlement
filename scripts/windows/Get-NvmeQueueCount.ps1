# Author: Carter Schonwald
# Read-only NVMe Get Features (Number of Queues), via Windows storage query.
$ErrorActionPreference = 'Stop'
Add-Type -TypeDefinition @'
using System;
using System.ComponentModel;
using System.Runtime.InteropServices;
using Microsoft.Win32.SafeHandles;
public static class NvmeQueueQuery {
 [DllImport("kernel32.dll", CharSet=CharSet.Unicode, SetLastError=true)]
 static extern SafeFileHandle CreateFile(string p, uint a, uint s, IntPtr sa, uint c, uint f, IntPtr t);
 [DllImport("kernel32.dll", SetLastError=true)]
 static extern bool DeviceIoControl(SafeFileHandle h, uint c, byte[] i, int n, byte[] o, int m, out int r, IntPtr v);
 public static string Read(int disk) {
  using (var h=CreateFile(@"\\.\PhysicalDrive"+disk,0,3,IntPtr.Zero,3,0,IntPtr.Zero)) {
   if(h.IsInvalid) throw new Win32Exception(Marshal.GetLastWin32Error());
   var b=new byte[4144];
   // Query header: AdapterProtocolSpecificProperty, PropertyStandardQuery.
   // Protocol: NVMe, Feature, FID 7, current value, data offset 40.
   uint[] fields={49,0,3,3,7,0,40,4096,0,0,0,0};
   for(int k=0;k<fields.Length;k++) Array.Copy(BitConverter.GetBytes(fields[k]),0,b,k*4,4);
   int returned;
   if(!DeviceIoControl(h,0x002D1400,b,b.Length,b,b.Length,out returned,IntPtr.Zero))
    throw new Win32Exception(Marshal.GetLastWin32Error());
   if(returned<48 || BitConverter.ToUInt32(b,0)!=48 || BitConverter.ToUInt32(b,4)!=48)
    throw new Exception("Unexpected descriptor size");
   uint value=BitConverter.ToUInt32(b,32);
   return String.Format("PhysicalDrive{0}: completion DW0=0x{1:X8}; allocated SQ={2}; allocated CQ={3}; returned bytes={4}",disk,value,(value&65535)+1,(value>>16)+1,returned);
  }
 }
}
'@
[NvmeQueueQuery]::Read(0)
[NvmeQueueQuery]::Read(1)
