unit utfile;

{$mode objfpc}
{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

Implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}UnixApi.Base, UnixApi.Unix, {$ENDIF}System.Classes, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}BaseUnix, Unix, {$ENDIF}Classes, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

Function File1 : TTestString;

var
  l,l2: longint;
begin
  try
    l:=filecreate('tfile2.dat');
    if (l<0) then
      FailExit('unable to create file');
    fileclose(l);
    l:=fileopen('tfile2.dat',fmopenread);
    if (filewrite(l,l,sizeof(l))>0) then
      FailExit('writing to read-only file succeeded');
    fileclose(l);
    deletefile('tfile2.dat');


    l:=filecreate('tfile2.dat');
    if (l<0) then
      FailExit('unable to create file (2)');
    fileclose(l);
    l:=fileopen('tfile2.dat',fmopenwrite);
    if (filewrite(l,l,sizeof(l))<>sizeof(l)) then
      FailExit('writing to write-only file failed');
    if (fileseek(l,0,fsFromBeginning)<>0) then
      FailExit('seeking write-only file failed');
    if (fileread(l,l2,sizeof(l))>=0) then
      FailExit('reading from write-only file succeeded');
    fileclose(l);

    l:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l<0) then
      FailExit('unable to open file in read-only mode and fmShareDenyWrite mode');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l2 < 0) then
      FailExit('opening two files as read-only with fmShareDenyWrite failed');
    fileclose(l2);
    l2:=fileopen('tfile2.dat',fmopenread or fmShareExclusive);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening file first as read-only with fmShareDenyWrite, and then again as fmopenread with fmShareExclusive succeeded');
      end;
    fileclose(l);


    l:=fileopen('tfile2.dat',fmopenwrite or fmShareExclusive);
    if (l<0) then
      FailExit('unable to open file in write-only and fmShareExclusive mode');
    l2:=fileopen('tfile2.dat',fmopenwrite or fmShareExclusive);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as write-only with fmShareExclusive succeeded');
      end;
    l2:=fileopen('tfile2.dat',fmopenwrite or fmShareDenyWrite);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening file first as write-only with fmShareExclusive, and then again as fmopenwrite with fmShareDenyWrite succeeded');
      end;
    fileclose(l);


    l:=fileopen('tfile2.dat',fmopenread or fmShareExclusive);
    if (l<0) then
      FailExit('unable to open file in read-only and fmShareExclusive mode');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareExclusive);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as read-only with fmShareExclusive succeeded');
      end;
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening file first as read-only with fmShareExclusive, and then again as fmopenread with fmShareDenyWrite succeeded');
      end;
    fileclose(l);


    l:=fileopen('tfile2.dat',fmopenread);
    if (l<0) then
      FailExit('unable to open file in read-only mode (2)');
    l2:=fileopen('tfile2.dat',fmopenread);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as read-only without sharing specified succeeded (should not, file is by default locked)');
      end;
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as read-only with fmShareDenyWrite succeeded (should not, file is by default locked)');
      end;
    fileclose(l);


    { should be same as no locking specified }
    l:=fileopen('tfile2.dat',fmopenread or fmShareCompat);
    if (l<0) then
      FailExit('unable to open file in read-only mode (3)');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareCompat);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as read-only with fmShareCompat succeeded (should be locked)');
      end;
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening file first as read-only fmShareCompat (should not have any effect), and then again as fmopenread with fmShareDenyWrite succeeded');
      end;
    fileclose(l);


    l:=fileopen('tfile2.dat',fmopenread or fmShareDenyNone);
    if (l<0) then
      FailExit('unable to open file in read-only mode and fmShareDenyNone mode');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyNone);
    if (l2 < 0) then
      FailExit('opening two files as read-only with fmShareDenyNone failed');
    fileclose(l2);
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l2 < 0) then
      FailExit('opening two files as read-only with fmShareDenyNone and then fmShareDenyWrite failed');
    fileclose(l2);
{ on Windows, fmShareExclusive checks whether the file is already open in any way by the current
  or another process. On Unix, that is not the case, and we also cannot check against a
  fmShareDenyNone mode
}
{$ifndef unix}
    l2:=fileopen('tfile2.dat',fmopenread or fmShareExclusive);
    if (l2 >= 0) then
      begin
        fileclose(l2);
        FailExit('opening two files as read-only with fmShareDenyNone and then fmShareExclusive succeeded');
      end;
{$endif}
    fileclose(l);

    l:=fileopen('tfile2.dat',fmopenread or fmShareDenyWrite);
    if (l<0) then
      FailExit('unable to open file in read-only mode and fmShareDenyWrite mode (2)');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyNone);
    if (l2 < 0) then
      FailExit('opening files as read-only with fmShareDenyWrite and then fmShareDenyNone failed');
    fileclose(l2);
    fileclose(l);


    l:=fileopen('tfile2.dat',fmopenwrite or fmShareDenyNone);
    if (l<0) then
      FailExit('unable to open file in write-only mode and fmShareDenyNone mode');
    l2:=fileopen('tfile2.dat',fmopenread or fmShareDenyNone);
    if (l2 < 0) then
      FailExit('opening two files as read/write-only with fmShareDenyNone failed');
    fileclose(l2);
  finally
    if (l>=0) then
      fileclose(l);
    deletefile('tfile2.dat');
  end;
end;

Function file2 : TTestString;

VAR
  dateTime: TDateTime;
  f : file;

BEGIN
  if FileExists('datetest.dat') then
    begin
    Assign(f,'datetest.dat');
    Erase(f);
    end;
  if FileExists('datetest.dat') then
    Exit('Error at 1000');
  FileClose(FileCreate('datetest.dat'));
  if not(FileExists('datetest.dat')) then
    Exit('Error at 1001');
  dateTime := IncMonth(Now, -1);
  if FileSetDate('datetest.dat', DateTimeToFileDate(dateTime))<>0 then
    Exit('Error at 1002');
  if FileExists('datetest.dat') then
    begin
    Assign(f,'datetest.dat');
    Erase(f);
    end;
end;

Procedure WriteBytes(aFileName : RawByteString; B : TBytes);

Var
  H : THandle;
begin
  if FileExists(aFileName) then
    if not DeleteFile(aFileName) then
      Raise EInOutError.Create('Previous file not deleted');
  H:=FileCreate(aFileName);
  if H<0 then
    Raise EInOutError.Create('File not created');
  FileWrite(H,B[0],Length(B));
  FileClose(H);
end;

Procedure WriteBytes(aFileName : UnicodeString; B : TBytes);

Var
  H : THandle;
begin
  if FileExists(aFileName) then
    if not DeleteFile(aFileName) then
      Raise EInOutError.Create('Previous file not deleted');
  H:=FileCreate(aFileName);
  if H<0 then
    Raise EInOutError.Create('File not created');
  FileWrite(H,B[0],Length(B));
  FileClose(H);
end;

Function GetFileContents1 : TTestString;

Const
  aCount = 10;

Var
  A,B : TBytes;
  I : integer;
  FN : AnsiString;

begin
  Result:='';
  SetLength(A,10);
  For I:=0 to aCount-1 do
    A[i]:=I;
  FN:='test.txt';
  WriteBytes(FN,A);
  B:=GetFileContents(FN);
  If Length(B)<>Length(A) then
    Result:='Sizes differ'
  else
    If Not CompareMem(Pointer(B),Pointer(A),Length(B)) then
      Result:='Contents differs';
end;

Function GetFileContents1U : TTestString;

Const
  aCount = 10;

Var
  A,B : TBytes;
  I : integer;
  FN : UnicodeString;

begin
  Result:='';
  SetLength(A,10);
  For I:=0 to aCount-1 do
    A[i]:=I;
  FN:='test.txt';
  WriteBytes(FN,A);
  B:=GetFileContents(FN);
  If Length(B)<>Length(A) then
    Result:='Sizes differ'
  else
    If Not CompareMem(Pointer(B),Pointer(A),Length(B)) then
      Result:='Contents differs';
end;

Function GetFileContents2 : TTestString;

Var
  A,B : UTF8String;
  FN : AnsiString;

begin
  Result:='';
  DefaultSystemCodePage:=CP_UTF8;
  A:='ëäü';
  FN:='test.txt';
  WriteBytes(FN,TEncoding.UTF8.GetAnsiBytes(A));
  B:=GetFileAsString(FN,TEncoding.UTF8);
  if A<>B then
    Result:='Contents differ';
end;

Function GetFileContents2U: TTestString;

Var
  A,B : UnicodeString;
  FN : UnicodeString;

begin
  Result:='';
  A:='ëäü';
  FN:='test.txt';
  WriteBytes(FN,TEncoding.Unicode.GetBytes(A));
  B:=GetFileAsString(FN);
  if A<>B then
    Result:='Contents differ';
end;

Function GetFileContents3U : TTestString;

Var
  A : UTF8String;
  B,AC : UnicodeString;
  FN : UnicodeString;

begin
  Result:='';
  DefaultSystemCodePage:=CP_UTF8;
  A:='ëäü';
  FN:='test.txt';
  WriteBytes(FN,TEncoding.UTF8.GetAnsiBytes(A));
  B:=GetFileAsString(FN,TEncoding.UTF8);
  AC:=UTF8Decode(A);
  if AC<>B then
    Result:='Contents differ';
end;



const
  SLockFile = 'utfile.lock';

procedure CreateLockedFile;

begin
  TFileStream.Create(SLockFile,fmCreate).Free;
end;


procedure OpenLockedFile;

begin
  TFileStream.Create(SLockFile,fmOpenRead or fmShareDenyNone).Free;
end;


procedure TestFileLock;

var
  lFile : TFileStream;
  lValue : Longint;

begin
  lValue:=0;
  lFile:=TFileStream.Create(SLockFile,fmCreate);
  try
    lFile.Write(lValue,SizeOf(lValue));
    AssertException('tw27998: Create of a file opened with fmCreate',EFCreateError,@CreateLockedFile);
    AssertException('tw27998: Open of a file opened with fmCreate',EFOpenError,@OpenLockedFile);
  finally
    lFile.Free;
  end;
  lFile:=TFileStream.Create(SLockFile,fmOpenRead or fmShareDenyNone);
  try
    AssertTrue('tw27998: File is not truncated by a failed create',lFile.Size=SizeOf(lValue));
  finally
    lFile.Free;
    DeleteFile(SLockFile);
  end;
end;


procedure TestFileAge;

var
  lName : String;

begin
  lName:=ExpandFileName('utfile.tmp');
  FileClose(FileCreate(lName));
  try
    AssertTrue('Absolute file name',Abs(Now-FileDateToDateTime(FileAge(lName)))<1/12);
    AssertTrue('Relative file name',Abs(Now-FileDateToDateTime(FileAge(ExtractRelativePath(GetCurrentDir+DirectorySeparator,lName))))<1/12);
  finally
    DeleteFile(lName);
  end;
end;


// Set the date of a file through the handle of an untyped file, and read it back
procedure CheckHandleDate(const aMsg : String; aDate : TDateTime);

const
  SFile = 'utfile.tmp';

var
  lDate : Int64;
  lFile : File;

begin
  lDate:=DateTimeToFileDate(aDate);
  Assign(lFile,SFile);
  Rewrite(lFile);
  try
    AssertTrue(aMsg+': Set date',FileSetDate(FileRec(lFile).Handle,lDate)=0);
    Close(lFile);
    Reset(lFile);
    AssertTrue(aMsg+': Get date',FileGetDate(FileRec(lFile).Handle)=lDate);
  finally
    Close(lFile);
    DeleteFile(SFile);
  end;
end;


procedure TestFileHandleDate;

begin
  CheckHandleDate('Last month',IncMonth(Now,-1));
  CheckHandleDate('2096',EncodeDate(2096,2,29));
end;


procedure TestFileDate2096;

const
  SFile = 'utfile.tmp';

var
  lDate : Int64;
  lHandle : THandle;

begin
  lDate:=DateTimeToFileDate(EncodeDate(2096,2,29));
  lHandle:=FileCreate(SFile);
  try
    AssertTrue('Set date',FileSetDate(lHandle,lDate)=0);
    FileClose(lHandle);
    lHandle:=FileOpen(SFile,fmOpenRead);
    AssertTrue('Get date',FileGetDate(lHandle)=lDate);
  finally
    FileClose(lHandle);
    DeleteFile(SFile);
  end;
end;


procedure TestDiskSize;

var
  lDisk : Byte;

begin
  lDisk:=3;
{$IFDEF UNIX}
  lDisk:=AddDisk('/');
{$ENDIF}
  AssertTrue('tw9985: Size of added disk',DiskSize(3)=DiskSize(lDisk));
end;


procedure CloseUnopenedFile;

var
  lFile : Text;

begin
  Assign(lFile,'utfile.txt');
  Close(lFile);
end;


procedure TestCloseUnopened;

var
  lCode : Longint;

begin
  lCode:=0;
  try
    CloseUnopenedFile;
  except
    on E : EInOutError do
      lCode:=E.ErrorCode;
  end;
  AssertEquals('tw12575: Error code for close of unopened file',103,lCode);
end;


{$IF DEFINED(LINUX) or DEFINED(SOLARIS)}
const
  SBigFile = 'utbigfile.dat';
  BigOffset = Int64(5) shl 30;
  BigMarker : Array[0..3] of AnsiChar = 'ABCD';
{$IFDEF SOLARIS}
  LockWrite = 2;
  LockNone = 3;
{$ELSE}
  LockWrite = 1;
  LockNone = 2;
{$ENDIF}

// Writes 4 characters past 4 GB
procedure CreateBigFile;

var
  lHandle: THandle;
begin
  lHandle:=FileCreate(SBigFile);
  AssertTrue('FileCreate',lHandle<>THandle(-1));
  AssertTrue('FileSeek past 4 GB on a new file',FileSeek(lHandle,BigOffset,fsFromBeginning)=BigOffset);
  AssertTrue('FileWrite past 4 GB',FileWrite(lHandle,BigMarker,SizeOf(BigMarker))=SizeOf(BigMarker));
  FileClose(lHandle);
end;


// Reads the characters back
procedure CheckBigSeek;

var
  lHandle: THandle;
  lBuf: array[0..3] of AnsiChar;
begin
  lHandle:=FileOpen(SBigFile,fmOpenRead);
  AssertTrue('FileOpen of a file larger than 4 GB',lHandle<>THandle(-1));
  AssertTrue('FileSeek to the end returns the 64-bit size',FileSeek(lHandle,Int64(0),fsFromEnd)=BigOffset+SizeOf(BigMarker));
  AssertTrue('FileSeek to an offset past 4 GB',FileSeek(lHandle,BigOffset,fsFromBeginning)=BigOffset);
  FillChar(lBuf,SizeOf(lBuf),0);
  AssertTrue('FileRead past 4 GB',FileRead(lHandle,lBuf,SizeOf(lBuf))=SizeOf(lBuf));
  AssertTrue('data read past 4 GB',lBuf=BigMarker);
  FileClose(lHandle);
end;


// Checks the size in the file information
procedure CheckBigSize;

var
  lStat: TStat;
  lInfo: TSearchRec;
begin
  AssertTrue('FpStat of a file larger than 4 GB',FpStat(SBigFile,lStat)=0);
  AssertTrue('st_size is the 64-bit size',lStat.st_size=BigOffset+SizeOf(BigMarker));
  AssertTrue('FindFirst of a file larger than 4 GB',FindFirst(SBigFile,faAnyFile,lInfo)=0);
  AssertTrue('TSearchRec.Size is the 64-bit size',lInfo.Size=BigOffset+SizeOf(BigMarker));
  FindClose(lInfo);
end;


// Locks the characters
procedure CheckBigLock;

var
  lHandle: cint;
  lLock: FLock;
begin
  lHandle:=FpOpen(SBigFile,O_RDWR);
  AssertTrue('FpOpen read/write of a file larger than 4 GB',lHandle>=0);
  FillChar(lLock,SizeOf(lLock),0);
  lLock.l_type:=LockWrite;
  lLock.l_whence:=SEEK_SET;
  lLock.l_start:=BigOffset;
  lLock.l_len:=SizeOf(BigMarker);
  AssertTrue('record lock past 4 GB',FpFcntl(lHandle,F_SetLk,lLock)=0);
  FillChar(lLock,SizeOf(lLock),0);
  lLock.l_type:=LockWrite;
  lLock.l_whence:=SEEK_SET;
  lLock.l_start:=BigOffset;
  lLock.l_len:=SizeOf(BigMarker);
  AssertTrue('F_GetLk past 4 GB',FpFcntl(lHandle,F_GetLk,lLock)=0);
  AssertTrue('own lock is not reported as a conflict',lLock.l_type=LockNone);
  AssertTrue('FpFlock of a file larger than 4 GB',FpFlock(lHandle,LOCK_EX)=0);
  FpClose(lHandle);
end;


// Truncates the file past 4 GB
procedure CheckBigTruncate;

var
  lHandle: THandle;
begin
  lHandle:=FileOpen(SBigFile,fmOpenReadWrite);
  AssertTrue('FileOpen read/write of a file larger than 4 GB',lHandle<>THandle(-1));
  AssertTrue('FileTruncate to a size past 4 GB',FileTruncate(lHandle,BigOffset+1));
  AssertTrue('size after FileTruncate',FileSeek(lHandle,Int64(0),fsFromEnd)=BigOffset+1);
  FileClose(lHandle);
end;


procedure TestBigFile;

begin
  try
    CreateBigFile;
    CheckBigSeek;
    CheckBigSize;
    CheckBigLock;
    CheckBigTruncate;
  finally
    DeleteFile(SBigFile);
  end;
end;
{$ENDIF}


// Creates aFileName with fmExclusive and aShare, and writes aData. Returns False if the file is not created.
function CreateExclusive(const aFileName : String; aShare : Integer; const aData : AnsiString) : Boolean;

var
  lHandle : THandle;

begin
  lHandle:=FileCreate(aFileName,fmExclusive or aShare,&600);
  Result:=lHandle<>feInvalidHandle;
  if not Result then
    Exit;
  if aData<>'' then
    FileWrite(lHandle,aData[1],Length(aData));
  FileClose(lHandle);
end;


// Returns the size of aFileName, -1 if there is no such file
function SizeOfFile(const aFileName : String) : Int64;

var
  lInfo : TSearchRec;

begin
  Result:=-1;
  if FindFirst(aFileName,faAnyFile,lInfo)=0 then
    Result:=lInfo.Size;
  FindClose(lInfo);
end;


procedure TestCreateExclusive;

const
  SFile = 'utexcl.tmp';

var
  lHandle : THandle;

begin
  DeleteFile(SFile);
  try
    AssertTrue('New file',CreateExclusive(SFile,0,'abc'));
    AssertFalse('Existing file',CreateExclusive(SFile,0,''));
    AssertFalse('Existing file with fmShareDenyNone',CreateExclusive(SFile,fmShareDenyNone,''));
    AssertTrue('Existing file is not changed',SizeOfFile(SFile)=3);
    DeleteFile(SFile);
    AssertTrue('New file with fmShareDenyNone',CreateExclusive(SFile,fmShareDenyNone,'xy'));
    lHandle:=FileCreate(SFile,fmShareExclusive,&600);
    AssertTrue('Existing file without fmExclusive',lHandle<>feInvalidHandle);
    FileClose(lHandle);
    AssertTrue('Existing file is truncated without fmExclusive',SizeOfFile(SFile)=0);
  finally
    DeleteFile(SFile);
  end;
end;


procedure TestStreamExclusive;

const
  SFile = 'utexcl.tmp';

var
  lError : String;
{$IFDEF UNIX}
  lStat : TStat;
{$ENDIF}

begin
  DeleteFile(SFile);
  try
    TFileStream.Create(SFile,fmCreate or fmExclusive,&600).Free;
    AssertTrue('New file',FileExists(SFile));
{$IFDEF UNIX}
    AssertTrue('Rights of new file',(fpStat(SFile,lStat)=0) and ((lStat.st_mode and &777)=&600));
{$ENDIF}
    lError:='';
    try
      TFileStream.Create(SFile,fmCreate or fmExclusive).Free;
    except
      on E : Exception do
        lError:=E.ClassName;
    end;
    AssertEquals('Exception for existing file','EFCreateError',lError);
  finally
    DeleteFile(SFile);
  end;
end;


{$IFDEF UNIX}
procedure TestExclusiveSymlink;

const
  SLink = 'utexcl.lnk';
  STarget = 'utexcl.tgt';

begin
  DeleteFile(SLink);
  AssertTrue('Create symbolic link',fpSymlink(PAnsiChar(AnsiString(STarget)),PAnsiChar(AnsiString(SLink)))=0);
  try
    AssertFalse('Dangling symbolic link',CreateExclusive(SLink,0,'z'));
    AssertFalse('Target is not created',FileExists(STarget));
  finally
    DeleteFile(SLink);
    DeleteFile(STarget);
  end;
end;
{$ENDIF}


begin
{$IF DEFINED(LINUX) or DEFINED(SOLARIS)}
  SysutilsTest('FileBig',@TestBigFile);
{$ENDIF}
  SysutilsTest('FileCreateExclusive',@TestCreateExclusive);
  SysutilsTest('FileStreamExclusive',@TestStreamExclusive);
{$IFDEF UNIX}
  SysutilsTest('FileExclusiveSymlink',@TestExclusiveSymlink);
{$ENDIF}
  SysutilsTest('FileLock',@TestFileLock);
  SysutilsTest('FileAge',@TestFileAge);
  SysutilsTest('FileHandleDate',@TestFileHandleDate);
  SysutilsTest('FileDate2096',@TestFileDate2096);
  SysutilsTest('FileDiskSize',@TestDiskSize);
  SysutilsTest('FileCloseUnopened',@TestCloseUnopened);
  SysutilsTest('tfile1',@file1);
  SysutilsTest('tfile2',@file2);
  SysutilsTest('GetFileContents1',@GetFileContents1);
  SysutilsTest('GetFileContents1U',@GetFileContents1U);
  SysutilsTest('GetFileContents2',@GetFileContents2);
  SysutilsTest('GetFileContents2U',@GetFileContents2U);
  SysutilsTest('GetFileContents3U',@GetFileContents3U);
end.
