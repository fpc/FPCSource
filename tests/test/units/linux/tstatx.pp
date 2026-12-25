{ %target=linux }
{ statx of a new file; tstatx and tstatx64 have the layout of struct statx of
  the kernel (Linux 6.16); stx_mnt_id is the mount ID of /proc/self/mountinfo
  and stx_dio_mem_align/stx_dio_offset_align are powers of two; fpStat,
  fpFStat and fpLStat give the same values as statx, so Stat has the layout
  of the kernel (on mips o32 st_blocks of Stat had 4 instead of 8 bytes and
  the times had 8 bytes with FPC_TIME_BITS64) }

{$mode objfpc}

uses
  ctypes,baseunix,unix,linux,sysutils;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: AnsiString);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


// Check the offset of a field against the kernel header
procedure CheckOffset(aCode: Integer; aOffset, aExpected: PtrUInt; const aName: AnsiString);

begin
  Check(aCode,aOffset=aExpected,'offset of '+aName+' is '+IntToStr(aOffset)+', expected '+IntToStr(aExpected));
end;


// Mount point of the mount with ID aId in /proc/self/mountinfo, '' if not found;
// aOk is false if the file cannot be read
function MountPointOf(aId: QWord; out aOk: Boolean): AnsiString;

var
  lFile: Text;
  lLine: AnsiString;
  lParts: TStringArray;

begin
  Result:='';
  AssignFile(lFile,'/proc/self/mountinfo');
  {$i-}
  Reset(lFile);
  {$i+}
  aOk:=IOResult=0;
  if not aOk then
    exit;
  try
    while not Eof(lFile) do
      begin
      ReadLn(lFile,lLine);
      { mount ID, parent ID, major:minor, root, mount point, ... }
      lParts:=lLine.Split([' ']);
      if (Length(lParts)>=5) and (lParts[0]=IntToStr(aId)) then
        exit(lParts[4]);
      end;
  finally
    CloseFile(lFile);
  end;
end;


// Check stx_mnt_id of aPath (a mount point) against /proc/self/mountinfo
procedure CheckMount(aCode: Integer; const aPath: AnsiString);

var
  lStx: tstatx;
  lOk: Boolean;
  lPoint: AnsiString;

begin
  FillChar(lStx,SizeOf(lStx),$ff);
  Check(aCode,statx(AT_FDCWD,PAnsiChar(aPath),0,STATX_BASIC_STATS or STATX_MNT_ID,lStx)=0,
    'statx '+aPath+' failed, errno '+IntToStr(fpgeterrno));
  if (lStx.stx_mask and STATX_MNT_ID)=0 then
    begin
    writeln('stx_mnt_id not supported (Linux < 5.8), not checked');
    exit;
    end;
  lPoint:=MountPointOf(lStx.stx_mnt_id,lOk);
  if not lOk then
    begin
    writeln('/proc/self/mountinfo not readable, stx_mnt_id not checked');
    exit;
    end;
  Check(aCode+1,lPoint=aPath,'stx_mnt_id of '+aPath+' is '+IntToStr(lStx.stx_mnt_id)+
    ', mount point of this ID in /proc/self/mountinfo is '''+lPoint+'''');
  if (lStx.stx_attributes_mask and STATX_ATTR_MOUNT_ROOT)<>0 then
    Check(aCode+2,(lStx.stx_attributes and STATX_ATTR_MOUNT_ROOT)<>0,'STATX_ATTR_MOUNT_ROOT not set for '+aPath);
end;


// Compare a Stat with the statx result of the same file
procedure CompareStat(aCode: Integer; const aName: AnsiString; const aSt: Stat; const aStx: tstatx);

begin
  Check(aCode,aSt.st_ino=aStx.stx_ino,aName+': st_ino '+IntToStr(aSt.st_ino)+', stx_ino '+IntToStr(aStx.stx_ino));
  Check(aCode+1,aSt.st_mode=aStx.stx_mode,aName+': st_mode '+IntToStr(aSt.st_mode)+', stx_mode '+IntToStr(aStx.stx_mode));
  Check(aCode+2,aSt.st_nlink=aStx.stx_nlink,aName+': st_nlink '+IntToStr(aSt.st_nlink)+', stx_nlink '+IntToStr(aStx.stx_nlink));
  Check(aCode+3,(aSt.st_uid=aStx.stx_uid) and (aSt.st_gid=aStx.stx_gid),aName+': st_uid/st_gid');
  Check(aCode+4,aSt.st_size=aStx.stx_size,aName+': st_size '+IntToStr(aSt.st_size)+', stx_size '+IntToStr(aStx.stx_size));
  Check(aCode+5,aSt.st_blksize=aStx.stx_blksize,aName+': st_blksize '+IntToStr(aSt.st_blksize)+', stx_blksize '+IntToStr(aStx.stx_blksize));
  Check(aCode+6,aSt.st_blocks=aStx.stx_blocks,aName+': st_blocks '+IntToStr(aSt.st_blocks)+', stx_blocks '+IntToStr(aStx.stx_blocks));
  Check(aCode+7,(aSt.st_mtime=aStx.stx_mtime.tv_sec) and (aSt.st_mtime_nsec=aStx.stx_mtime.tv_nsec),
    aName+': st_mtime '+IntToStr(aSt.st_mtime)+'.'+IntToStr(aSt.st_mtime_nsec)+
    ', stx_mtime '+IntToStr(aStx.stx_mtime.tv_sec)+'.'+IntToStr(aStx.stx_mtime.tv_nsec));
  Check(aCode+8,(aSt.st_ctime=aStx.stx_ctime.tv_sec) and (aSt.st_ctime_nsec=aStx.stx_ctime.tv_nsec),
    aName+': st_ctime '+IntToStr(aSt.st_ctime)+', stx_ctime '+IntToStr(aStx.stx_ctime.tv_sec));
end;


// fpStat, fpFStat and fpLStat of a new file with some blocks against statx
procedure CheckStat;

const
  cFileName = 'tstatx.tmp';

var
  lFd: cint;
  lData: array[0..9999] of Byte;
  lSt: Stat;
  lStx: tstatx;

begin
  FillChar(lData,SizeOf(lData),1);
  lFd:=fpOpen(PAnsiChar(cFileName),O_RDWR or O_CREAT or O_TRUNC,&600);
  Check(70,lFd>=0,'open '+cFileName+', errno '+IntToStr(fpgeterrno));
  Check(71,fpWrite(lFd,lData,SizeOf(lData))=SizeOf(lData),'write, errno '+IntToStr(fpgeterrno));
  { so st_blocks is not 0 }
  fpFSync(lFd);

  FillChar(lStx,SizeOf(lStx),0);
  Check(72,statx(AT_FDCWD,PAnsiChar(cFileName),0,STATX_BASIC_STATS,lStx)=0,'statx '+cFileName+', errno '+IntToStr(fpgeterrno));

  FillChar(lSt,SizeOf(lSt),$ff);
  Check(73,fpStat(PAnsiChar(cFileName),lSt)=0,'fpStat failed, errno '+IntToStr(fpgeterrno));
  CompareStat(80,'fpStat',lSt,lStx);

  FillChar(lSt,SizeOf(lSt),$ff);
  Check(74,fpFStat(lFd,lSt)=0,'fpFStat failed, errno '+IntToStr(fpgeterrno));
  CompareStat(90,'fpFStat',lSt,lStx);

  FillChar(lSt,SizeOf(lSt),$ff);
  Check(75,fpLStat(PAnsiChar(cFileName),@lSt)=0,'fpLStat failed, errno '+IntToStr(fpgeterrno));
  CompareStat(100,'fpLStat',lSt,lStx);

  fpClose(lFd);
  fpUnlink(PAnsiChar(cFileName));
  writeln('fpStat, fpFStat, fpLStat: st_blocks ',lSt.st_blocks,', st_size ',lSt.st_size);
end;


function IsPowerOfTwo(aValue: QWord): Boolean;

begin
  Result:=(aValue<>0) and ((aValue and (aValue-1))=0);
end;


var
  un : utsname;
  mystatx : tstatx;
  res : cint;
  f : text;
  st,major,minor : shortstring;
  i,p,e : longint;
  err : word;
  major_release, minor_release : longint;
begin
  { the layout does not need the system call }
  CheckOffset(10,PtrUInt(@pstatx(nil)^.stx_dev_minor),$8c,'stx_dev_minor');
  CheckOffset(11,PtrUInt(@pstatx(nil)^.stx_mnt_id),$90,'stx_mnt_id');
  CheckOffset(12,PtrUInt(@pstatx(nil)^.stx_dio_mem_align),$98,'stx_dio_mem_align');
  CheckOffset(13,PtrUInt(@pstatx(nil)^.stx_dio_offset_align),$9c,'stx_dio_offset_align');
  CheckOffset(14,PtrUInt(@pstatx(nil)^.stx_subvol),$a0,'stx_subvol');
  CheckOffset(15,PtrUInt(@pstatx(nil)^.stx_atomic_write_unit_min),$a8,'stx_atomic_write_unit_min');
  CheckOffset(16,PtrUInt(@pstatx(nil)^.stx_atomic_write_unit_max),$ac,'stx_atomic_write_unit_max');
  CheckOffset(17,PtrUInt(@pstatx(nil)^.stx_atomic_write_segments_max),$b0,'stx_atomic_write_segments_max');
  CheckOffset(18,PtrUInt(@pstatx(nil)^.stx_dio_read_offset_align),$b4,'stx_dio_read_offset_align');
  CheckOffset(19,PtrUInt(@pstatx(nil)^.stx_atomic_write_unit_max_opt),$b8,'stx_atomic_write_unit_max_opt');
  CheckOffset(20,PtrUInt(@pstatx(nil)^.__spare3),$c0,'__spare3');
  Check(21,SizeOf(tstatx)=$100,'size of tstatx is '+IntToStr(SizeOf(tstatx))+', expected 256');

  CheckOffset(30,PtrUInt(@pstatx64(nil)^.stx_mnt_id),$90,'tstatx64.stx_mnt_id');
  CheckOffset(31,PtrUInt(@pstatx64(nil)^.stx_dio_mem_align),$98,'tstatx64.stx_dio_mem_align');
  CheckOffset(32,PtrUInt(@pstatx64(nil)^.stx_subvol),$a0,'tstatx64.stx_subvol');
  CheckOffset(33,PtrUInt(@pstatx64(nil)^.stx_dio_read_offset_align),$b4,'tstatx64.stx_dio_read_offset_align');
  CheckOffset(34,PtrUInt(@pstatx64(nil)^.__spare3),$c0,'tstatx64.__spare3');
  Check(35,SizeOf(tstatx64)=$100,'size of tstatx64 is '+IntToStr(SizeOf(tstatx64))+', expected 256');

  fpuname(un);
  st:=un.release;
  for i:=1 to UTSNAME_LENGTH do
    if st[i]='.' then
      begin
        p:=i;
        major:=system.copy(st,1,p-1);
        system.val(major,major_release,err);
        if err<>0 then
          begin
            writeln('Unable to parse first part of linux version ',st,'(',major,') correctly');
            halt(2);
          end;
        break;
      end;

  for i:=p+1 to UTSNAME_LENGTH do
    if st[i]='.' then
      begin
        e:=i;
        minor:=system.copy(st,p+1,e-p-1);
        system.val(minor,minor_release,err);
        if err<>0 then
          begin
            writeln('Unable to second part of parse linux version ',st,'i(',minor,') correctly');
            halt(2);
          end;
        break;
      end;
  if (major_release<4) or ((major_release=4) and (minor_release<11)) then
    begin
      writeln('This version of Linux: ',st,' does not have fstatx syscall');
      halt(0);
    end
  else
    writeln('This linux version ',st,' should support statx syscall');

  assign(f,'test.txt');
  rewrite(f);
  write(f,'ccccc');
  close(f);
  res:=statx(AT_FDCWD,'test.txt',AT_SYMLINK_NOFOLLOW,STATX_ALL,mystatx);
  erase(f);
  if res<>0 then
    begin
      halt(1);
    end;
  writeln('statx.stx_mask = %',binstr(mystatx.stx_mask,32));
  writeln('statx.size = ',mystatx.stx_size);
  if mystatx.stx_size<>5 then
    halt(1);
  writeln('statx.mode = %',binstr(mystatx.stx_mode,16));

  CheckMount(40,'/');
  if FileExists('/proc/self/mountinfo') then
    CheckMount(50,'/proc');

  { the program file: if the file system reports the direct I/O alignment,
    both values are powers of two }
  FillChar(mystatx,SizeOf(mystatx),$ff);
  Check(60,statx(AT_FDCWD,PAnsiChar(ParamStr(0)),0,STATX_BASIC_STATS or STATX_DIOALIGN,mystatx)=0,
    'statx '+ParamStr(0)+' failed, errno '+IntToStr(fpgeterrno));
  if (mystatx.stx_mask and STATX_DIOALIGN)=0 then
    writeln('direct I/O alignment not reported')
  else
    begin
    if mystatx.stx_dio_mem_align<>0 then
      Check(61,IsPowerOfTwo(mystatx.stx_dio_mem_align) and IsPowerOfTwo(mystatx.stx_dio_offset_align),
        'stx_dio_mem_align '+IntToStr(mystatx.stx_dio_mem_align)+', stx_dio_offset_align '+IntToStr(mystatx.stx_dio_offset_align));
    writeln('stx_dio_mem_align ',mystatx.stx_dio_mem_align,', stx_dio_offset_align ',mystatx.stx_dio_offset_align);
    end;

  CheckStat;
  writeln('ok');
end.
