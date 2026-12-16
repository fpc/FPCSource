{ %target=linux }
{ %cpu=i386,arm,m68k,powerpc,sparc,mips,mipsel,riscv32,xtensa }
{ fpStatFS64 uses statfs64 with the layout of struct statfs64 of the kernel;
  DiskFree and DiskSize use it. With a path of a file system with 2^32 or
  more blocks as parameter (e.g. XFS with 1 KiB blocks on a 5 TiB file),
  fpStatFS must fail with EOVERFLOW and the 64 bit functions must not;
  without parameter TStatfs of fpStatFS has the same values as TStatfs64 and
  the block and file counts in the right order (on mips TStatfs had the field
  order of the other targets) }
program tstatfs1;

{$mode objfpc}{$h+}

uses
  BaseUnix, Unix, SysUtils;

var
  lPath: AnsiString;
  lBig: Boolean;
  lFs: TStatfs;
  lFs64, lFFs64: TStatfs64;
  lRes, lFd: cint;
  lDrive: Byte;
  lSize, lFree: Int64;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


begin
  { layout of struct statfs64 }
{$if defined(cpumips)}
  Check(1,PtrUInt(@PStatfs64(nil)^.blocks)=16,'offset of blocks');
  Check(2,PtrUInt(@PStatfs64(nil)^.bavail)=48,'offset of bavail');
  Check(3,SizeOf(TStatfs64)=96,'size is '+IntToStr(SizeOf(TStatfs64))+', expected 96');
{$else}
  Check(1,PtrUInt(@PStatfs64(nil)^.blocks)=8,'offset of blocks');
  Check(2,PtrUInt(@PStatfs64(nil)^.fsid)=48,'offset of fsid');
{$if defined(cpui386) or defined(cpum68k)}
  Check(3,SizeOf(TStatfs64)=84,'size is '+IntToStr(SizeOf(TStatfs64))+', expected 84');
{$else}
  { arm: 88 with EABI, the kernel accepts 84 and 88 }
  Check(3,(SizeOf(TStatfs64)=88) {$ifdef cpuarm}or (SizeOf(TStatfs64)=84){$endif},
    'size is '+IntToStr(SizeOf(TStatfs64))+', expected 88');
{$endif}
{$endif}

  lBig:=ParamCount>=1;
  if lBig then
    lPath:=ParamStr(1)
  else
    lPath:='/';

  FillChar(lFs64,SizeOf(lFs64),$55);
  Check(10,fpStatFS64(PAnsiChar(lPath),@lFs64)=0,'fpStatFS64 failed, errno '+IntToStr(fpgeterrno));
  Check(11,lFs64.bsize>0,'bsize is '+IntToStr(lFs64.bsize));
  Check(12,(lFs64.blocks>0) and (lFs64.bfree<=lFs64.blocks) and (lFs64.bavail<=lFs64.blocks),
    'blocks '+IntToStr(lFs64.blocks)+', bfree '+IntToStr(lFs64.bfree)+', bavail '+IntToStr(lFs64.bavail));
  Check(13,lFs64.namelen>0,'namelen is '+IntToStr(lFs64.namelen));

  lFd:=fpOpen(PAnsiChar(lPath),O_RDONLY);
  Check(20,lFd>=0,'open '+lPath);
  FillChar(lFFs64,SizeOf(lFFs64),$aa);
  Check(21,fpfStatFS64(lFd,@lFFs64)=0,'fpfStatFS64 failed, errno '+IntToStr(fpgeterrno));
  fpClose(lFd);
  Check(22,(lFFs64.fstype=lFs64.fstype) and (lFFs64.bsize=lFs64.bsize) and (lFFs64.blocks=lFs64.blocks) and
    (lFFs64.fsid[0]=lFs64.fsid[0]) and (lFFs64.fsid[1]=lFs64.fsid[1]) and (lFFs64.namelen=lFs64.namelen),
    'fpfStatFS64 and fpStatFS64 differ');

  lRes:=fpStatFS(PAnsiChar(lPath),@lFs);
  if lBig then
    begin
    Check(30,lFs64.blocks shr 32<>0,'not a file system with 2^32 or more blocks: '+IntToStr(lFs64.blocks));
    Check(31,(lRes=-1) and (fpgeterrno=ESysEOVERFLOW),'fpStatFS: result '+IntToStr(lRes)+', errno '+IntToStr(fpgeterrno)+', expected EOVERFLOW');
    end
  else
    begin
    Check(32,lRes=0,'fpStatFS failed, errno '+IntToStr(fpgeterrno));
    Check(33,(lFs.fstype=lFs64.fstype) and (lFs.bsize=lFs64.bsize) and (lFs.blocks=lFs64.blocks) and
      (lFs.fsid[0]=lFs64.fsid[0]) and (lFs.fsid[1]=lFs64.fsid[1]) and (lFs.namelen=lFs64.namelen) and
      (lFs.frsize=lFs64.frsize),'fpStatFS and fpStatFS64 differ');
    Check(34,(lFs.bfree<=lFs.blocks) and (lFs.bavail<=lFs.bfree) and (lFs.ffree<=lFs.files),
      'fpStatFS: blocks '+IntToStr(lFs.blocks)+', bfree '+IntToStr(lFs.bfree)+', bavail '+IntToStr(lFs.bavail)+
      ', files '+IntToStr(lFs.files)+', ffree '+IntToStr(lFs.ffree));
    end;

  { DiskSize and DiskFree of SysUtils }
  lDrive:=SysUtils.AddDisk(lPath);
  lSize:=SysUtils.DiskSize(lDrive);
  lFree:=SysUtils.DiskFree(lDrive);
  Check(40,lSize=Int64(lFs64.blocks)*lFs64.bsize,'DiskSize is '+IntToStr(lSize)+', expected '+IntToStr(Int64(lFs64.blocks)*lFs64.bsize));
  Check(41,(lFree>=0) and (lFree<=lSize),'DiskFree is '+IntToStr(lFree));

  writeln('ok: ',lPath,' ',lSize,' bytes, ',lFs64.blocks,' blocks of ',lFs64.bsize);
end.
