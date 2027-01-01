{ Tests of ExeInfo: the build-id of an executable, and the file with its debug info.
  The test program needs separate debug info and a build-id. }
unit utexeinfo;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, System.ExeInfo;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, exeinfo;
{$ENDIF FPC_DOTTEDUNITS}

var
  gRoot: RawByteString;
  gBinDir: RawByteString;
  gGlobal: RawByteString;
  gExe: RawByteString;
  gDebugFile: RawByteString;
  gLinkName: RawByteString;
  gSearchPath: AnsiString;

// Copies aSource to aDest, creating the directories of aDest
procedure CopyFileTo(const aSource, aDest: RawByteString);

var
  lIn, lOut: File;
  lBuf: array[0..4095] of Byte;
  lCount: Longint;

begin
  ForceDirectories(ExtractFileDir(aDest));
  AssignFile(lIn,aSource);
  FileMode:=fmOpenRead;
  Reset(lIn,1);
  AssignFile(lOut,aDest);
  Rewrite(lOut,1);
  repeat
    BlockRead(lIn,lBuf,SizeOf(lBuf),lCount);
    BlockWrite(lOut,lBuf,lCount);
  until lCount<SizeOf(lBuf);
  CloseFile(lOut);
  CloseFile(lIn);
end;


// Writes a file with the given text, creating its directories
procedure WriteTextFile(const aFileName, aText: RawByteString);

var
  lFile: Text;

begin
  ForceDirectories(ExtractFileDir(aFileName));
  AssignFile(lFile,aFileName);
  Rewrite(lFile);
  Write(lFile,aText);
  CloseFile(lFile);
end;


// Overwrites the bytes of aFileName at aOffset with aData
procedure PatchFile(const aFileName: RawByteString; aOffset: Int64; const aData: RawByteString);

var
  lFile: File;

begin
  AssignFile(lFile,aFileName);
  FileMode:=fmOpenReadWrite;
  Reset(lFile,1);
  Seek(lFile,aOffset);
  BlockWrite(lFile,aData[1],Length(aData));
  CloseFile(lFile);
end;


// The offset of the last occurrence of aText in aFileName, or -1
function FindLastInFile(const aFileName: RawByteString; const aText: RawByteString): Int64;

var
  lFile: File;
  lData: RawByteString;

begin
  AssignFile(lFile,aFileName);
  FileMode:=fmOpenRead;
  Reset(lFile,1);
  SetLength(lData,FileSize(lFile));
  BlockRead(lFile,lData[1],Length(lData));
  CloseFile(lFile);
  Result:=Length(lData)-Length(aText);
  while (Result>=0) and (CompareByte(lData[Result+1],aText[1],Length(aText))<>0) do
    Dec(Result);
end;


// Deletes aDir and everything in it
procedure DeleteTree(const aDir: RawByteString);

var
  lInfo: TRawByteSearchRec;

begin
  if FindFirst(aDir+'/*',faAnyFile,lInfo)=0 then
    begin
    repeat
      if (lInfo.Name<>'.') and (lInfo.Name<>'..') then
        if (lInfo.Attr and faDirectory)<>0 then
          DeleteTree(aDir+'/'+lInfo.Name)
        else
          DeleteFile(aDir+'/'+lInfo.Name);
    until FindNext(lInfo)<>0;
    FindClose(lInfo);
    end;
  RemoveDir(aDir);
end;


// The build-id of aFileName, or '' if it has none
function GetBuildId(const aFileName: RawByteString): RawByteString;

var
  lExe: TExeFile;
  lId: ansistring;

begin
  Result:='';
  if OpenExeFile(lExe,aFileName) and ReadBuildId(lExe,lId) then
    Result:=lId;
  CloseExeFile(lExe);
end;


// The offset of the build-id bytes in aFileName, or -1
function GetBuildIdOffset(const aFileName: RawByteString): Int64;

var
  lExe: TExeFile;
  lOfs, lLen: Longint;

begin
  Result:=-1;
  if OpenExeFile(lExe,aFileName) and FindExeSection(lExe,'.note.gnu.build-id',lOfs,lLen) then
    Result:=lOfs+16;
  CloseExeFile(lExe);
end;


// The debug file found by ReadDebugLink for aExe, or '' if none
function FindDebugFile(const aExe: RawByteString): RawByteString;

var
  lExe: TExeFile;
  lFn: ansistring;

begin
  Result:='';
  if not OpenExeFile(lExe,aExe) then
    Exit('cannot open '+aExe);
  if ReadDebugLink(lExe,lFn) then
    Result:=lFn;
  CloseExeFile(lExe);
end;


// The debug file found by the shortstring ReadDebugLink for aExe, or '' if none
function FindDebugFileShort(const aExe: RawByteString): RawByteString;

var
  lExe: TExeFile;
  lFn: shortstring;

begin
  Result:='';
  if not OpenExeFile(lExe,aExe) then
    Exit('cannot open '+aExe);
  if ReadDebugLink(lExe,lFn) then
    Result:=lFn;
  CloseExeFile(lExe);
end;


// Checks the debug file that ReadDebugLink finds for the copy of the program
procedure CheckDebugFile(const aName: string; const aExpected: RawByteString);

begin
  AssertEquals(aName,string(aExpected),string(FindDebugFile(gExe)));
end;


// Returns the name of the debug file of the copy of the program in a .build-id directory
function GetBuildIdFile: RawByteString;

var
  lBuildId: RawByteString;

begin
  lBuildId:=GetBuildId(gExe);
  AssertTrue('The program has a build-id',Length(lBuildId)>=4);
  Result:=gGlobal+'/.build-id/'+Copy(lBuildId,1,2)+'/'+Copy(lBuildId,3,Length(lBuildId))+'.debug';
end;


// Copies the program to gBinDir in a new directory gRoot, and changes to gRoot
Function SetupExeInfo : TTestString;

var
  lFound: RawByteString;

begin
  Result:='';
  gSearchPath:=DebugInfoSearchPath;
  DebugInfoSearchPath:='';
  lFound:=FindDebugFile(RawByteString(ParamStr(0)));
  if (lFound='') or not FileExists(lFound) then
    Exit('The program has no separate debug info');
  gDebugFile:=ExpandFileName(lFound);
  gLinkName:=ExtractFileName(lFound);
  gRoot:=IncludeTrailingPathDelimiter(RawByteString(GetTempDir(False)))+'utexeinfo'+RawByteString(IntToStr(GetProcessID));
  gBinDir:=gRoot+'/bin/';
  gGlobal:=gRoot+'/global';
  gExe:=gBinDir+'prog';
  CopyFileTo(RawByteString(ParamStr(0)),gExe);
  ChDir(gRoot);
end;


// Deletes gRoot
Function TearDownExeInfo : TTestString;

begin
  Result:='';
  DebugInfoSearchPath:=gSearchPath;
  if gRoot='' then
    Exit;
  ChDir(ExtractFileDir(gDebugFile));
  DeleteTree(gRoot);
  gRoot:='';
end;


Function TestDebugLinkOrder : TTestString;

begin
  Result:='';
  CheckDebugFile('No debug file','');
  CopyFileTo(gDebugFile,gBinDir+'.debug/'+gLinkName);
  CheckDebugFile('Directory .debug of the program',gBinDir+'.debug/'+gLinkName);
  AssertEquals('Directory .debug of the program, shortstring',string(gBinDir+'.debug/'+gLinkName),string(FindDebugFileShort(gExe)));
  CopyFileTo(gDebugFile,gBinDir+gLinkName);
  CheckDebugFile('Directory of the program before .debug',gBinDir+gLinkName);
  DeleteFile(gBinDir+gLinkName);
  CopyFileTo(gDebugFile,gRoot+'/'+gLinkName);
  CheckDebugFile('Current directory before the directory of the program',gLinkName);
end;


Function TestDebugLinkSearchPath : TTestString;

var
  lFile: RawByteString;

begin
  Result:='';
  lFile:=gGlobal+gBinDir+gLinkName;
  CopyFileTo(gDebugFile,lFile);
  CheckDebugFile('Search path not set','');
  DebugInfoSearchPath:=gRoot+'/missing:'+gGlobal+'/';
  CheckDebugFile('Search path',lFile);
  DebugInfoSearchPath:=gGlobal;
  CheckDebugFile('Search path without trailing separator',lFile);
  DebugInfoSearchPath:=':'+gGlobal+':';
  CheckDebugFile('Search path with empty entries',lFile);
end;


Function TestDebugLinkCRC : TTestString;

var
  lFile: RawByteString;

begin
  Result:='';
  lFile:=gGlobal+gBinDir+gLinkName;
  DebugInfoSearchPath:=gGlobal;
  WriteTextFile(gBinDir+'.debug/'+gLinkName,'not the debug info');
  CopyFileTo(gDebugFile,lFile);
  CheckDebugFile('A file with another CRC is skipped',lFile);
  DeleteFile(lFile);
  CheckDebugFile('Only a file with another CRC','');
end;


Function TestReadBuildId : TTestString;

var
  lBuildId: RawByteString;
  I: Integer;

begin
  Result:='';
  lBuildId:=GetBuildId(gExe);
  AssertTrue('Length of the build-id',(Length(lBuildId)>=4) and not Odd(Length(lBuildId)));
  for I:=1 to Length(lBuildId) do
    AssertTrue('The build-id is lowercase hexadecimal: '+lBuildId,lBuildId[I] in ['0'..'9','a'..'f']);
  AssertEquals('Build-id of the debug file',string(lBuildId),string(GetBuildId(gDebugFile)));
end;


Function TestBuildIdSearch : TTestString;

var
  lFile: RawByteString;
  lOffset: Int64;

begin
  Result:='';
  lFile:=GetBuildIdFile;
  CopyFileTo(gDebugFile,lFile);
  CheckDebugFile('Search path not set','');
  DebugInfoSearchPath:=gRoot+'/missing:'+gGlobal+'/';
  CheckDebugFile('Build-id file',lFile);
  CopyFileTo(gDebugFile,gBinDir+gLinkName);
  CheckDebugFile('Build-id file before the debug link',lFile);
  lOffset:=GetBuildIdOffset(lFile);
  AssertTrue('The debug file has a build-id note',lOffset>0);
  PatchFile(lFile,lOffset,#$FF#$FF#$FF#$FF);
  CheckDebugFile('A file with another build-id is skipped',gBinDir+gLinkName);
  DeleteFile(gBinDir+gLinkName);
  CheckDebugFile('Only a file with another build-id','');
  DeleteFile(lFile);
  WriteTextFile(lFile,'not the debug info');
  CheckDebugFile('Not an executable file','');
end;


Function TestBuildIdWithoutLink : TTestString;

var
  lFile: RawByteString;
  lOffset: Int64;

begin
  Result:='';
  DebugInfoSearchPath:=gGlobal;
  lFile:=GetBuildIdFile;
  lOffset:=FindLastInFile(gExe,'.gnu_debuglink'#0);
  AssertTrue('The program has the name of the debug link section',lOffset>0);
  PatchFile(gExe,lOffset,'.gnu_debuglinX');
  CopyFileTo(gDebugFile,gBinDir+gLinkName);
  CheckDebugFile('No build-id file','');
  CopyFileTo(gDebugFile,lFile);
  CheckDebugFile('Build-id file',lFile);
end;


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=AddSuite('ExeInfo',@SetupExeInfo,@TearDownExeInfo,nil,True);
  AddTest('DebugLinkOrder',@TestDebugLinkOrder,lSuite);
  AddTest('DebugLinkSearchPath',@TestDebugLinkSearchPath,lSuite);
  AddTest('DebugLinkCRC',@TestDebugLinkCRC,lSuite);
  AddTest('ReadBuildId',@TestReadBuildId,lSuite);
  AddTest('BuildIdSearch',@TestBuildIdSearch,lSuite);
  AddTest('BuildIdWithoutLink',@TestBuildIdWithoutLink,lSuite);
end;


initialization
  RegisterTests;
end.
