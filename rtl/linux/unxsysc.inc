{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2001 by Free Pascal development team

    Some calls for the unix unit.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 ***********************************************************************}

Function  fpFlock (fd,mode : cint) : cint;
begin
  fpflock:=do_Syscall(Syscall_nr_flock,fd,mode);
end;

{$ifndef cpu64}
{ the generic system calls of 32 bit targets (riscv32) have only statfs64 and
  fstatfs64, with the numbers of statfs and fstatfs }
{$if not declared(SysCall_nr_statfs64)}
  {$define STATFS_ONLY_64}
{$endif}

Function  fpfStatFS64 (Fd: cint; Info:pstatfs64):cint;
begin
{$ifdef android}
  fpfstatfs64:=-1;
{$else}
{$ifdef STATFS_ONLY_64}
  fpfstatfs64:=do_SysCall(SysCall_nr_fstatfs,fd,TSysParam(SizeOf(TStatfs64)),TSysParam(info))
{$else}
  fpfstatfs64:=do_SysCall(SysCall_nr_fstatfs64,fd,TSysParam(SizeOf(TStatfs64)),TSysParam(info))
{$endif}
{$endif android}
end;

Function  fpStatFS64 (Path:PAnsiChar; Info:pstatfs64):cint;
begin
{$ifdef android}
  fpStatFS64:=-1;
{$else}
{$ifdef STATFS_ONLY_64}
  fpstatfs64:=do_SysCall(SysCall_nr_statfs,TSysParam(path),TSysParam(SizeOf(TStatfs64)),TSysParam(Info))
{$else}
  fpstatfs64:=do_SysCall(SysCall_nr_statfs64,TSysParam(path),TSysParam(SizeOf(TStatfs64)),TSysParam(Info))
{$endif}
{$endif android}
end;

{$ifdef STATFS_ONLY_64}
{ fill a TStatfs from a TStatfs64, EOVERFLOW like the statfs system call if a
  value does not fit }
Function StatFS64To32(res: cint; const Info64: TStatfs64; Info: pstatfs): cint;
begin
  StatFS64To32:=res;
  if res<>0 then
    exit;
  if ((Info64.blocks or Info64.bfree or Info64.bavail) shr 32<>0) or
     ((Info64.files<>high(cuint64)) and (Info64.files shr 32<>0)) or
     ((Info64.ffree<>high(cuint64)) and (Info64.ffree shr 32<>0)) then
    begin
      fpseterrno(ESysEOVERFLOW);
      exit(-1);
    end;
  FillChar(Info^,SizeOf(Info^),0);
  Info^.fstype:=Info64.fstype;
  Info^.bsize:=Info64.bsize;
  Info^.blocks:=culong(Info64.blocks);
  Info^.bfree:=culong(Info64.bfree);
  Info^.bavail:=culong(Info64.bavail);
  Info^.files:=culong(Info64.files);
  Info^.ffree:=culong(Info64.ffree);
  Info^.fsid:=Info64.fsid;
  Info^.namelen:=Info64.namelen;
  Info^.frsize:=Info64.frsize;
  Info^.flags:=Info64.flags;
end;
{$endif STATFS_ONLY_64}
{$endif not cpu64}

Function  fpfStatFS (Fd: cint; Info:pstatfs):cint;
{$ifdef STATFS_ONLY_64}
var
  Info64: TStatfs64;
{$endif}
begin
{$ifdef android}
  fpfstatfs:=-1;
{$else}
{$ifdef STATFS_ONLY_64}
  fpfstatfs:=StatFS64To32(fpfStatFS64(fd,@Info64),Info64,Info);
{$else}
  fpfstatfs:=do_SysCall(SysCall_nr_fstatfs,fd,TSysParam(info))
{$endif}
{$endif android}
end;

Function  fpStatFS  (Path:PAnsiChar; Info:pstatfs):cint;
{$ifdef STATFS_ONLY_64}
var
  Info64: TStatfs64;
{$endif}
begin
{$ifdef android}
  fpStatFS:=-1;
{$else}
{$ifdef STATFS_ONLY_64}
  fpstatfs:=StatFS64To32(fpStatFS64(path,@Info64),Info64,Info);
{$else}
  fpstatfs:=do_SysCall(SysCall_nr_statfs,TSysParam(path),TSysParam(Info))
{$endif}
{$endif android}
end;

Function  fpfsync (fd : cint) : cint;

begin
  fpfsync:=do_SysCall(syscall_nr_fsync, fd);
end;

{$ifndef android}

{--------------------------------
      Port IO functions
--------------------------------}

{$ifdef cpui386}

Function IOperm (From,Num : cuint; Value : cint) : boolean;
{
  Set permissions on NUM ports starting with port FROM to VALUE
  this works ONLY as root.
}

begin
  IOPerm:=do_Syscall(Syscall_nr_ioperm,from,num,value)=0;
end;

Function IoPL(Level : cint) : Boolean;

begin
  IOPL:=do_Syscall(Syscall_nr_iopl,level)=0;
end;

{$endif cpui386}

{$endif android}
