{ Tests of the SysUtils routines that depend on the Windows API. }
unit utsyswin;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  WinApi.Windows, System.SysUtils, System.Classes, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Windows, SysUtils, Classes, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

const
  FSCTL_SET_REPARSE_POINT = $900A4;
  IO_REPARSE_TAG_MOUNT_POINT = $A0000003;
  FILE_FLAG_OPEN_REPARSE_POINT = $200000;
  FILE_READ_EA = $8;
  SYMBOLIC_LINK_FLAG_DIRECTORY = 1;
  SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE = 2;
  SDDL_REVISION_1 = 1;
  { read attributes, delete, read and write the ACL, synchronize }
  cRestrictedSD: UnicodeString = 'D:P(A;;0x170080;;;WD)';
  cOpenSD: UnicodeString = 'D:P(A;;FA;;;WD)';


  cJunctionNames : Array[0..3] of UnicodeString = ('\junction','\deadjunction','\lockedjunction','\targetdir');
  cLinkNames : Array[0..4] of UnicodeString = ('\filelink','\deadlink','\rellink','\lockedlink','\target.txt');

function ConvertStringSecurityDescriptorToSecurityDescriptorW(aStringSD: PWideChar; aRevision: DWORD;
  out aSD: PSECURITY_DESCRIPTOR; aSize: PULONG): BOOL; stdcall; external 'advapi32';

function CreateSymbolicLinkW(aLinkName, aTargetName: PWideChar; aFlags: DWORD): BOOLEAN; stdcall; external 'kernel32';

var
  gBase : UnicodeString;
  gFile,gRenamed : String;

// Returns the temporary directory of the system before the test changes TMP and TEMP
function SystemTempDir: UnicodeString;

begin
  SetLength(Result,MAX_PATH+1);
  SetLength(Result,GetTempPathW(Length(Result),PWideChar(Result)));
end;


// Creates aName below gBase, makes it the temporary directory and checks GetTempDir and GetTempFileName
procedure CheckTempDir(const aName: UnicodeString);

var
  lDir, lFile: UnicodeString;
  lTemp, lTempFile: String;
  lHandle: THandle;

begin
  lDir:=gBase+aName;
  CreateDirectoryW(PWideChar(lDir),nil);
  AssertTrue('test directory created',DirectoryExists(lDir));
  SetEnvironmentVariableW('TMP',PWideChar(lDir));
  SetEnvironmentVariableW('TEMP',PWideChar(lDir));
  try
    lTemp:=GetTempDir;
    AssertTrue('GetTempDir is the directory: '+UTF8Encode(UnicodeString(lTemp)),UnicodeString(lTemp)=lDir+'\');
    AssertTrue('GetTempDir exists',DirectoryExists(lTemp));
    lTempFile:=GetTempFileName;
    lFile:=UnicodeString(lTempFile);
    AssertTrue('GetTempFileName is in the directory: '+UTF8Encode(lFile),Copy(lFile,1,Length(lDir)+1)=lDir+'\');
    lHandle:=FileCreate(lTempFile);
    AssertTrue('file of GetTempFileName can be created',lHandle<>THandle(-1));
    FileClose(lHandle);
    AssertTrue('created file is found by its UnicodeString name',FileExists(lFile));
    DeleteFileW(PWideChar(lFile));
  finally
    RemoveDirectoryW(PWideChar(lDir));
  end;
end;


// Checks that GetTempDir follows TMP before TEMP, and is not empty without either
procedure CheckOrder;

var
  lTmpDir, lTempDir: UnicodeString;

begin
  lTmpDir:=gBase+'ttempdirwin_tmp';
  lTempDir:=gBase+'ttempdirwin_temp';
  CreateDirectoryW(PWideChar(lTmpDir),nil);
  CreateDirectoryW(PWideChar(lTempDir),nil);
  try
    SetEnvironmentVariableW('TMP',PWideChar(lTmpDir));
    SetEnvironmentVariableW('TEMP',PWideChar(lTempDir));
    AssertTrue('TMP is used before TEMP: '+GetTempDir,UnicodeString(GetTempDir)=lTmpDir+'\');
    SetEnvironmentVariableW('TMP',nil);
    AssertTrue('TEMP is used without TMP: '+GetTempDir,UnicodeString(GetTempDir)=lTempDir+'\');
    SetEnvironmentVariableW('TEMP',nil);
    AssertTrue('GetTempDir is not empty without TMP and TEMP',GetTempDir<>'');
    AssertTrue('GetTempDir without TMP and TEMP exists: '+GetTempDir,DirectoryExists(GetTempDir));
  finally
    RemoveDirectoryW(PWideChar(lTmpDir));
    RemoveDirectoryW(PWideChar(lTempDir));
  end;
end;


// Checks that GetTempDir uses DefaultRTLFileSystemCodePage when it differs from DefaultSystemCodePage
procedure CheckFileSystemCodePage(const aName: UnicodeString);

var
  lDir: UnicodeString;
  lTemp: String;

begin
  lDir:=gBase+aName;
  CreateDirectoryW(PWideChar(lDir),nil);
  SetEnvironmentVariableW('TMP',PWideChar(lDir));
  try
    lTemp:=GetTempDir;
{$if SizeOf(Char)=1}
    AssertTrue('GetTempDir has the RTL file system code page',StringCodePage(lTemp)=DefaultRTLFileSystemCodePage);
{$endif}
    AssertTrue('GetTempDir keeps the characters of the directory',UnicodeString(lTemp)=lDir+'\');
    AssertTrue('GetTempDir exists',DirectoryExists(lTemp));
  finally
    RemoveDirectoryW(PWideChar(lDir));
  end;
end;


procedure TestTempDir;

var
  lOldTmp,lOldTemp : UnicodeString;

begin
  gBase:=SystemTempDir;
  AssertTrue('System temporary directory',gBase<>'');
  lOldTmp:=GetEnvironmentVariable(UnicodeString('TMP'));
  lOldTemp:=GetEnvironmentVariable(UnicodeString('TEMP'));
  try
    CheckTempDir('utsyswin_'#$00E9#$00FC#$20AC);
    CheckOrder;
    DefaultRTLFileSystemCodePage:=CP_UTF8;
    CheckFileSystemCodePage('utsyswin_'#$4E2D#$6587#$03A9);
    DefaultSystemCodePage:=CP_UTF8;
    CheckTempDir('utsyswin_'#$4E2D#$6587#$03A9);
    AssertEquals('GetTempDir(False) and GetTempDir(True)',GetTempDir(True),GetTempDir(False));
  finally
    SetEnvironmentVariableW('TMP',PWideChar(lOldTmp));
    SetEnvironmentVariableW('TEMP',PWideChar(lOldTemp));
  end;
end;


// Open the reparse point aName itself with aAccess
function OpenLink(const aName: UnicodeString; aAccess: DWORD): THandle;

begin
  Result:=CreateFileW(PWideChar(aName),aAccess,FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,nil,
                      OPEN_EXISTING,FILE_FLAG_OPEN_REPARSE_POINT or FILE_FLAG_BACKUP_SEMANTICS,0);
end;


// True when aName exists as a reparse point
function IsReparsePoint(const aName: UnicodeString): Boolean;

var
  lAttr: DWORD;

begin
  lAttr:=GetFileAttributesW(PWideChar(aName));
  Result:=(lAttr<>INVALID_FILE_ATTRIBUTES) and ((lAttr and FILE_ATTRIBUTE_REPARSE_POINT)<>0);
end;


// Create directory aName as a junction to the absolute directory aTarget
function CreateJunction(const aName, aTarget: UnicodeString): Boolean;

var
  lSubst: UnicodeString;
  lBuf: array of Byte;
  lPath: PWideChar;
  lHandle: THandle;
  lReturned: DWORD;
  lDataLen: Integer;

begin
  Result:=False;
  if not CreateDirectoryW(PWideChar(aName),nil) then
    exit;
  lSubst:='\??\'+aTarget;
  lDataLen:=8+(Length(lSubst)+1+Length(aTarget)+1)*SizeOf(WideChar);
  SetLength(lBuf,8+lDataLen);
  FillChar(lBuf[0],Length(lBuf),0);
  PDWORD(@lBuf[0])^:=IO_REPARSE_TAG_MOUNT_POINT;
  PWord(@lBuf[4])^:=lDataLen;
  PWord(@lBuf[8])^:=0;
  PWord(@lBuf[10])^:=Length(lSubst)*SizeOf(WideChar);
  PWord(@lBuf[12])^:=(Length(lSubst)+1)*SizeOf(WideChar);
  PWord(@lBuf[14])^:=Length(aTarget)*SizeOf(WideChar);
  lPath:=PWideChar(@lBuf[16]);
  Move(PWideChar(lSubst)^,lPath^,Length(lSubst)*SizeOf(WideChar));
  Move(PWideChar(aTarget)^,lPath[Length(lSubst)+1],Length(aTarget)*SizeOf(WideChar));
  lHandle:=OpenLink(aName,GENERIC_WRITE);
  if lHandle=INVALID_HANDLE_VALUE then
    exit;
  Result:=DeviceIoControl(lHandle,FSCTL_SET_REPARSE_POINT,@lBuf[0],Length(lBuf),nil,0,@lReturned,nil);
  CloseHandle(lHandle);
  Result:=Result and IsReparsePoint(aName);
end;


// Create a symbolic link aName to aTarget, false when the account may not create links
function CreateSymLink(const aName, aTarget: UnicodeString; aDir: Boolean): Boolean;

var
  lFlags: DWORD;

begin
  lFlags:=SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE;
  if aDir then
    lFlags:=lFlags or SYMBOLIC_LINK_FLAG_DIRECTORY;
  Result:=CreateSymbolicLinkW(PWideChar(aName),PWideChar(aTarget),lFlags);
  if not Result then
    Result:=CreateSymbolicLinkW(PWideChar(aName),PWideChar(aTarget),lFlags and SYMBOLIC_LINK_FLAG_DIRECTORY);
  Result:=Result and IsReparsePoint(aName);
end;


// Set the ACL of the reparse point aName itself from the SDDL string aSD
function SetLinkSecurity(const aName, aSD: UnicodeString): Boolean;

var
  lSD: PSECURITY_DESCRIPTOR;
  lHandle: THandle;

begin
  Result:=False;
  if not ConvertStringSecurityDescriptorToSecurityDescriptorW(PWideChar(aSD),SDDL_REVISION_1,lSD,nil) then
    exit;
  lHandle:=OpenLink(aName,WRITE_DAC);
  if lHandle<>INVALID_HANDLE_VALUE then
    begin
    Result:=SetKernelObjectSecurity(lHandle,DACL_SECURITY_INFORMATION,lSD);
    CloseHandle(lHandle);
    end;
  LocalFree(HLOCAL(lSD));
end;


procedure TestJunctions;

var
  lDir,lTargetDir,lName : UnicodeString;

begin
  lDir:=SystemTempDir+'utsyswin_junction'+UnicodeString(IntToStr(GetCurrentProcessId));
  lTargetDir:=lDir+'\targetdir';
  AssertTrue('Create directory',ForceDirectories(lTargetDir));
  try
    if not CreateJunction(lDir+'\junction',lTargetDir) then
      IgnoreExit('Cannot create junctions');
    AssertTrue('DirectoryExists on junction',DirectoryExists(lDir+'\junction'));
    AssertTrue('FileExists on junction',not FileExists(lDir+'\junction'));
    AssertTrue('create dangling junction',CreateJunction(lDir+'\deadjunction',lDir+'\missing'));
    AssertTrue('DirectoryExists on dangling junction',not DirectoryExists(lDir+'\deadjunction'));
    AssertTrue('DirectoryExists on dangling junction without following it',DirectoryExists(lDir+'\deadjunction',False));
    AssertTrue('create restricted junction',CreateJunction(lDir+'\lockedjunction',lTargetDir));
    AssertTrue('restrict junction',SetLinkSecurity(lDir+'\lockedjunction',cRestrictedSD));
    AssertTrue('DirectoryExists on junction with unreadable reparse data',DirectoryExists(lDir+'\lockedjunction'));
    SetLinkSecurity(lDir+'\lockedjunction',cOpenSD);
  finally
    for lName in cJunctionNames do
      RemoveDirectoryW(PWideChar(lDir+lName));
    RemoveDirectoryW(PWideChar(lDir));
  end;
end;


// Checks the date of the target of link aLink
procedure CheckLinkDate(const aLink,aTarget : UnicodeString);

var
  lDate : TDateTime;
  lInfo : TDateTimeInfoRec;

begin
  lDate:=EncodeDate(2001,2,3)+EncodeTime(4,5,6,0);
  AssertTrue('Set date of target',FileSetDate(aTarget,DateTimeToFileDate(lDate))=0);
  AssertTrue('FileGetDateTimeInfo follows file link',FileGetDateTimeInfo(String(aLink),lInfo,True));
  AssertTrue('TimeStamp of followed link is the target date',Abs(lInfo.TimeStamp-lDate)<2/SecsPerDay);
  AssertTrue('FileGetDateTimeInfo on file link itself',FileGetDateTimeInfo(String(aLink),lInfo,False));
end;


procedure TestSymbolicLinks;

var
  lDir,lTargetDir,lTargetFile,lName : UnicodeString;
  lInfo : TDateTimeInfoRec;

begin
  lDir:=SystemTempDir+'utsyswin_link'+UnicodeString(IntToStr(GetCurrentProcessId));
  lTargetDir:=lDir+'\targetdir';
  lTargetFile:=lDir+'\target.txt';
  AssertTrue('Create directory',ForceDirectories(lTargetDir));
  try
    FileClose(FileCreate(lTargetFile));
    if not CreateSymLink(lDir+'\filelink',lTargetFile,False) then
      IgnoreExit('Cannot create symbolic links');
    AssertTrue('FileExists on file link',FileExists(lDir+'\filelink'));
    AssertTrue('DirectoryExists on file link',not DirectoryExists(lDir+'\filelink'));
    AssertTrue('create dangling file link',CreateSymLink(lDir+'\deadlink',lDir+'\missing.txt',False));
    AssertTrue('FileExists on dangling file link',not FileExists(lDir+'\deadlink'));
    AssertTrue('FileExists on dangling file link without following it',FileExists(lDir+'\deadlink',False));
    AssertTrue('create directory link',CreateSymLink(lDir+'\dirlink',lTargetDir,True));
    AssertTrue('DirectoryExists on directory link',DirectoryExists(lDir+'\dirlink'));
    AssertTrue('create relative file link',CreateSymLink(lDir+'\rellink','target.txt',False));
    AssertTrue('FileExists on relative file link',FileExists(lDir+'\rellink'));
    AssertTrue('create restricted file link',CreateSymLink(lDir+'\lockedlink',lTargetFile,False));
    AssertTrue('restrict file link',SetLinkSecurity(lDir+'\lockedlink',cRestrictedSD));
    AssertTrue('FileExists on file link with unreadable reparse data',FileExists(lDir+'\lockedlink'));
    SetLinkSecurity(lDir+'\lockedlink',cOpenSD);
    CheckLinkDate(lDir+'\filelink',lTargetFile);
    CheckLinkDate(lDir+'\rellink',lTargetFile);
    AssertTrue('FileGetDateTimeInfo follows directory link',FileGetDateTimeInfo(String(lDir+'\dirlink'),lInfo,True));
    AssertTrue('FileGetDateTimeInfo on dangling file link',not FileGetDateTimeInfo(String(lDir+'\deadlink'),lInfo,True));
    AssertTrue('FileGetDateTimeInfo on dangling file link itself',FileGetDateTimeInfo(String(lDir+'\deadlink'),lInfo,False));
  finally
    for lName in cLinkNames do
      DeleteFileW(PWideChar(lDir+lName));
    RemoveDirectoryW(PWideChar(lDir+'\dirlink'));
    RemoveDirectoryW(PWideChar(lTargetDir));
    RemoveDirectoryW(PWideChar(lDir));
  end;
end;


// Return the value of aName read directly with GetEnvironmentVariableW
function ApiValue(const aName: UnicodeString): UnicodeString;

var
  lLen: DWORD;

begin
  lLen:=GetEnvironmentVariableW(PWideChar(aName),nil,0);
  if lLen=0 then
    exit('');
  SetLength(Result,lLen);
  lLen:=GetEnvironmentVariableW(PWideChar(aName),PWideChar(Result),lLen);
  SetLength(Result,lLen);
end;


// Return the Windows system directory
function ApiSystemDir: UnicodeString;

var
  lBuf: array[0..MAX_PATH] of WideChar;

begin
  SetString(Result,PWideChar(@lBuf),GetSystemDirectoryW(@lBuf,Length(lBuf)));
end;


// Return dwFileVersionMS of aFile read with the W version API
function ApiFileVersion(const aFile: UnicodeString): Cardinal;

var
  lSize, lHandle: DWORD;
  lBlock: array of Byte;
  lInfo: Pointer;
  lLen: UINT;

begin
  Result:=0;
  lSize:=GetFileVersionInfoSizeW(PWideChar(aFile),@lHandle);
  if lSize=0 then
    exit;
  SetLength(lBlock,lSize);
  if GetFileVersionInfoW(PWideChar(aFile),0,lSize,@lBlock[0]) and
     VerQueryValueW(@lBlock[0],'\',lInfo,lLen) then
    Result:=PVSFixedFileInfo(lInfo)^.dwFileVersionMS;
end;


procedure TestEnvironment;

const
  cValue: UnicodeString = 'Gr'#$00FC#$00DF'e '#$0416' '#$20AC;
  cLatin: UnicodeString = 'Gr'#$00FC#$00DF'e';
  cUpperName: UnicodeString = #$00C4#$00D6#$00DC'_VAR';
  cLowerName: UnicodeString = #$00E4#$00F6#$00FC'_var';
  cFileName: UnicodeString = 'tgetenvwin_'#$0416#$03A9#$4E2D'.dll';
  cNames : Array[0..6] of UnicodeString = ('TGETENVWIN_EMPTY','TGETENVWIN_LATIN','TGETENVWIN_LONG','TGETENVWIN_MISSING','TGETENVWIN_MiXeD','TGETENVWIN_VALUE','TGETENVWIN_mixed');

var
  lU, lLong, lSys, lCopy, lName : UnicodeString;
  lA : AnsiString;
  lVer,lCopyVer : Cardinal;

begin
  try
    lU:=GetEnvironmentVariable(UnicodeString('PATH'));
    AssertTrue('PATH unicode equals API',(lU<>'') and (lU=ApiValue('PATH')));
    AssertTrue('PATH ansi equals API',GetEnvironmentVariable(AnsiString('PATH'))=AnsiString(ApiValue('PATH')));
    SetEnvironmentVariableW('TGETENVWIN_MiXeD','abc');
    AssertTrue('ascii name case-insensitive unicode',GetEnvironmentVariable(UnicodeString('tgetenvwin_mixed'))='abc');
    AssertTrue('ascii name case-insensitive ansi',GetEnvironmentVariable(AnsiString('TGETENVWIN_mixed'))='abc');
    SetEnvironmentVariableW(PWideChar(cUpperName),'found');
    if ApiValue(cLowerName)='found' then
      AssertTrue('non-ascii name case-insensitive unicode',GetEnvironmentVariable(cLowerName)='found');
    SetEnvironmentVariableW('TGETENVWIN_VALUE',PWideChar(cValue));
    AssertTrue('non-ascii value unicode',GetEnvironmentVariable(UnicodeString('TGETENVWIN_VALUE'))=cValue);
    SetEnvironmentVariableW('TGETENVWIN_LATIN',PWideChar(cLatin));
    lA:=GetEnvironmentVariable(AnsiString('TGETENVWIN_LATIN'));
    AssertTrue('non-ascii value ansi equals the value converted to the ansi code page',lA=AnsiString(cLatin));
    AssertTrue('missing variable unicode',GetEnvironmentVariable(UnicodeString('TGETENVWIN_MISSING'))='');
    AssertTrue('missing variable ansi',GetEnvironmentVariable(AnsiString('TGETENVWIN_MISSING'))='');
    AssertTrue('empty name unicode',GetEnvironmentVariable(UnicodeString(''))='');
    AssertTrue('empty name ansi',GetEnvironmentVariable(AnsiString(''))='');
    SetEnvironmentVariableW('TGETENVWIN_EMPTY','');
    AssertTrue('empty value',GetEnvironmentVariable(UnicodeString('TGETENVWIN_EMPTY'))='');
    lLong:=StringOfChar(WideChar('x'),5000)+cValue;
    SetEnvironmentVariableW('TGETENVWIN_LONG',PWideChar(lLong));
    AssertTrue('long value unicode',GetEnvironmentVariable(UnicodeString('TGETENVWIN_LONG'))=lLong);
    AssertTrue('long value ansi',GetEnvironmentVariable(AnsiString('TGETENVWIN_LONG'))=AnsiString(lLong));
    lSys:=ApiSystemDir;
    lVer:=ApiFileVersion(lSys+'\kernel32.dll');
    if lVer<>0 then
      begin
      AssertTrue('GetFileVersion unicode equals API',GetFileVersion(lSys+'\kernel32.dll')=lVer);
      AssertTrue('GetFileVersion ansi equals API',GetFileVersion(AnsiString(lSys+'\kernel32.dll'))=lVer);
      lCopy:=GetTempDir(False)+cFileName;
      if CopyFileW(PWideChar(lSys+'\kernel32.dll'),PWideChar(lCopy),False) then
        begin
        lVer:=GetFileVersion(lCopy);
        lCopyVer:=ApiFileVersion(lCopy);
        DeleteFileW(PWideChar(lCopy));
        AssertTrue('API version of non-ansi file name',lCopyVer<>0);
        AssertTrue('GetFileVersion unicode with non-ansi file name',lVer=lCopyVer);
        end;
      end;
    DefaultSystemCodePage:=CP_UTF8;
    lA:=GetEnvironmentVariable(AnsiString('TGETENVWIN_VALUE'));
    AssertTrue('non-ascii value ansi with DefaultSystemCodePage=CP_UTF8',UnicodeString(lA)=cValue);
    AssertTrue('non-ascii name ansi with DefaultSystemCodePage=CP_UTF8',GetEnvironmentVariable(UTF8Encode(cUpperName))='found');
  finally
    SetEnvironmentVariableW(PWideChar(cUpperName),nil);
    for lName in cNames do
      SetEnvironmentVariableW(PWideChar(lName),nil);
  end;
end;


// Creates gFile with some content
procedure MakeFile;

var
  lHandle: THandle;

begin
  DeleteFile(gRenamed);
  lHandle:=FileCreate(gFile);
  FileWrite(lHandle,'abc',3);
  FileClose(lHandle);
end;


// True if gFile can be renamed while open; renames it back
function CanRename: Boolean;

begin
  Result:=RenameFile(gFile,gRenamed);
  if Result then
    RenameFile(gRenamed,gFile);
end;


procedure TestShareDenyNone;

var
  lHandle, lSecond : THandle;
  lStream : TFileStream;

begin
  gFile:=ExpandFileName('utsyswin.tmp');
  gRenamed:=ExpandFileName('utsyswin2.tmp');
  try
    MakeFile;
    AssertTrue('default fmShareDenyNoneFlags',fmShareDenyNoneFlags=FILE_SHARE_READ or FILE_SHARE_WRITE);
    lHandle:=FileOpen(gFile,fmOpenRead or fmShareDenyNone);
    AssertTrue('FileOpen with fmShareDenyNone',lHandle<>THandle(-1));
    lSecond:=FileOpen(gFile,fmOpenReadWrite or fmShareDenyNone);
    AssertTrue('a second FileOpen for writing is shared',lSecond<>THandle(-1));
    FileClose(lSecond);
    AssertTrue('renaming is not shared by default',not CanRename);
    FileClose(lHandle);
    fmShareDenyNoneFlags:=FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE;
    lHandle:=FileOpen(gFile,fmOpenRead or fmShareDenyNone);
    AssertTrue('FileOpen with fmShareDenyNone and delete sharing',lHandle<>THandle(-1));
    AssertTrue('FileOpen shares renaming with FILE_SHARE_DELETE',CanRename);
    AssertTrue('FileOpen shares deleting with FILE_SHARE_DELETE',DeleteFile(gFile));
    FileClose(lHandle);
    AssertTrue('file is gone after closing',not FileExists(gFile));
    MakeFile;
    lStream:=TFileStream.Create(gFile,fmOpenRead or fmShareDenyNone);
    AssertTrue('TFileStream shares renaming with FILE_SHARE_DELETE',CanRename);
    lStream.Free;
    lHandle:=FileCreate(gFile,fmShareDenyNone,0);
    AssertTrue('FileCreate with fmShareDenyNone',lHandle<>THandle(-1));
    AssertTrue('FileCreate shares renaming with FILE_SHARE_DELETE',CanRename);
    FileClose(lHandle);
    fmShareDenyNoneFlags:=FILE_SHARE_READ or FILE_SHARE_WRITE;
    lHandle:=FileCreate(gFile,fmShareDenyNone,0);
    AssertTrue('FileCreate does not share renaming by default',not CanRename);
    FileClose(lHandle);
    lHandle:=FileOpen(gFile,fmOpenRead or $50);
    AssertTrue('FileOpen with an unknown share mode',lHandle<>THandle(-1));
    lSecond:=FileOpen(gFile,fmOpenRead or fmShareDenyNone);
    AssertTrue('an unknown share mode shares nothing',lSecond=THandle(-1));
    FileClose(lHandle);
  finally
    fmShareDenyNoneFlags:=FILE_SHARE_READ or FILE_SHARE_WRITE;
    DeleteFile(gFile);
    DeleteFile(gRenamed);
  end;
end;


// Returns the bytes of aValue
function HexBytes(const aValue : RawByteString) : String;

var
  I : Integer;

begin
  Result:='';
  for I:=1 to Length(aValue) do
    Result:=Result+IntToHex(Ord(aValue[I]),2)+' ';
end;


// Checks the names that the single byte FindFirst and FindNext find in aDir
procedure CheckFound(const aName : String; const aDir : UnicodeString; const aExpected : Array of RawByteString);

var
  lInfo : TRawByteSearchRec;
  lAgain : TUnicodeSearchRec;
  lFound : Array of RawByteString;
  lName : UnicodeString;
  lSame : Boolean;
  I,J : Integer;

begin
  lFound:=Nil;
  if FindFirst(UTF8Encode(aDir+'*'),faAnyFile and not faDirectory,lInfo)=0 then
    repeat
      SetLength(lFound,Length(lFound)+1);
      lFound[High(lFound)]:=lInfo.Name;
    until FindNext(lInfo)<>0;
  FindClose(lInfo);
  AssertEquals(aName+': number of files',Length(aExpected),Length(lFound));
  for I:=0 to High(aExpected) do
    begin
    lSame:=False;
    for J:=0 to High(lFound) do
      lSame:=lSame or (HexBytes(lFound[J])=HexBytes(aExpected[I]));
    AssertTrue(aName+': found '+HexBytes(aExpected[I]),lSame);
    end;
  for I:=0 to High(lFound) do
    begin
    AssertEquals(aName+': code page of '+HexBytes(lFound[I]),DefaultRTLFileSystemCodePage,StringCodePage(lFound[I]));
    lName:=UnicodeString(lFound[I]);
    AssertTrue(aName+': no path in '+HexBytes(lFound[I]),(Pos('\',lName)=0) and (Pos('/',lName)=0) and (Pos(':',lName)=0) and (lName<>'..'));
    if FindFirst(aDir+lName,faAnyFile and not faDirectory,lAgain)=0 then
      begin
      FindClose(lAgain);
      AssertEquals(aName+': file found by '+HexBytes(lFound[I]),lName,lAgain.Name);
      end;
    end;
end;


// Returns the bytes that code page aCodePage has for aName
function Narrow(const aName: UnicodeString; aCodePage: TSystemCodePage): RawByteString;

begin
  Result:='';
  widestringmanager.Unicode2AnsiMoveProc(PUnicodeChar(aName),Result,aCodePage,Length(aName));
end;


// Creates the empty file aName
procedure CreateEmptyFile(const aName : UnicodeString);

var
  lHandle : THandle;

begin
  lHandle:=FileCreate(aName);
  AssertTrue('Create file',lHandle<>THandle(-1));
  FileClose(lHandle);
end;


procedure TestFindBestFit;

const
  cDoubleByte : Array[0..3] of TSystemCodePage = (932,936,949,950);
  STraversal = UnicodeString('..'#$FF3C'x.txt');
  SAccent = UnicodeString('b'#$00E9'.txt');
  SPathChars = UnicodeString('c'#$FF1A#$FF0F'.txt');
  SDots = UnicodeString(#$FF0E#$FF0E);
  SSnowman = UnicodeString('d'#$2603'.txt');

var
  lRoot : UnicodeString;
  lExpected : RawByteString;
  I : Integer;

begin
  lRoot:=SystemTempDir+'utsyswin_find'+UnicodeString(IntToStr(GetCurrentProcessId));
  try
    AssertTrue('Create directories',ForceDirectories(lRoot+'\a') and ForceDirectories(lRoot+'\b') and ForceDirectories(lRoot+'\c'));
    CreateEmptyFile(lRoot+'\a\'+STraversal);
    CreateEmptyFile(lRoot+'\b\a.txt');
    CreateEmptyFile(lRoot+'\b\'+SAccent);
    CreateEmptyFile(lRoot+'\b\'+SPathChars);
    CreateEmptyFile(lRoot+'\b\'+SDots);
    CreateEmptyFile(lRoot+'\c\'+SSnowman);
    SetMultiByteRTLFileSystemCodePage(1252);
    CheckFound('cp1252 FindFirst',lRoot+'\a\',['..|x.txt']);
    CheckFound('cp1252 FindNext',lRoot+'\b\',['a.txt','b'#$E9'.txt','c||.txt','||']);
    CheckFound('cp1252 without look-alike',lRoot+'\c\',['d|.txt']);
    SetMultiByteRTLFileSystemCodePage(CP_UTF8);
    CheckFound('utf-8',lRoot+'\a\',[UTF8Encode(STraversal)]);
    if IsValidCodePage(54936) then
      begin
      lExpected:=Narrow(STraversal,54936);
      AssertTrue('gb18030 conversion',(lExpected<>'') and (Pos('\',lExpected)=0));
      SetMultiByteRTLFileSystemCodePage(54936);
      CheckFound('gb18030',lRoot+'\a\',[lExpected]);
      end;
    if IsValidCodePage(37) then
      begin
      lExpected:=Narrow('..|x.txt',37);
      AssertEquals('cp37 conversion',8,Length(lExpected));
      SetMultiByteRTLFileSystemCodePage(37);
      CheckFound('cp37',lRoot+'\a\',[lExpected]);
      end;
    for I:=0 to High(cDoubleByte) do
      if IsValidCodePage(cDoubleByte[I]) then
        begin
        SetMultiByteRTLFileSystemCodePage(cDoubleByte[I]);
        CheckFound('cp'+IntToStr(cDoubleByte[I]),lRoot+'\c\',['d|.txt']);
        end;
  finally
    SetMultiByteRTLFileSystemCodePage(CP_UTF8);
    DeleteFile(lRoot+'\a\'+STraversal);
    DeleteFile(lRoot+'\b\a.txt');
    DeleteFile(lRoot+'\b\'+SAccent);
    DeleteFile(lRoot+'\b\'+SPathChars);
    DeleteFile(lRoot+'\b\'+SDots);
    DeleteFile(lRoot+'\c\'+SSnowman);
    RemoveDir(lRoot+'\a');
    RemoveDir(lRoot+'\b');
    RemoveDir(lRoot+'\c');
    RemoveDir(lRoot);
  end;
end;


{$IF SizeOf(Char)=2}
procedure TestWideNames;

const
  cWide = UnicodeChar($0101);

var
  lDir,lFile : String;
  lInfo : TSearchRec;

begin
  lDir:=SystemTempDir+'utsyswin'+IntToStr(GetCurrentProcessId)+cWide;
  lFile:='f'+cWide+'.txt';
  AssertTrue('Create directory',CreateDir(lDir));
  try
    CreateEmptyFile(lDir+'\'+lFile);
    AssertEquals('FindFirst',0,FindFirst(lDir+'\*.txt',faAnyFile,lInfo));
    FindClose(lInfo);
    AssertEquals('Name in TSearchRec',lFile,lInfo.Name);
    AssertTrue('Set current directory',SetCurrentDir(lDir));
    AssertTrue('GetCurrentDir',Pos(cWide,GetCurrentDir)>0);
  finally
    SetCurrentDir(ExtractFileDir(lDir));
    DeleteFile(lDir+'\'+lFile);
    RemoveDir(lDir);
  end;
end;
{$ENDIF}


begin
  SysUtilsTest('WinTempDir',@TestTempDir);
  SysUtilsTest('WinJunctions',@TestJunctions);
  SysUtilsTest('WinSymbolicLinks',@TestSymbolicLinks);
  SysUtilsTest('WinEnvironment',@TestEnvironment);
  SysUtilsTest('WinShareDenyNone',@TestShareDenyNone);
  SysUtilsTest('WinFindBestFit',@TestFindBestFit);
{$IF SizeOf(Char)=2}
  SysUtilsTest('WinWideNames',@TestWideNames);
{$ENDIF}
end.
