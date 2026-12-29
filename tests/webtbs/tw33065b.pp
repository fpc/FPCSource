{ %TARGET=linux }
{ %OPT=-gl }
{ %NEEDLIBRARY }
{ %DELFILES=tw33065a }
{ Debug info of a library compiled with -Xg is in a separate file }
program tw33065b;

{$mode objfpc}{$H+}

uses
  dl, SysUtils, exeinfo;

function LibProcAddress: CodePointer; external 'tw33065a' name 'LibProcAddress';


procedure Fail(const aMessage: string);

begin
  Writeln(aMessage);
  Halt(1);
end;


// True if aFileName has a section with DWARF line info.
function HasLineInfo(const aFileName: string): Boolean;

var
  lExe: TExeFile;
  lOfs, lLen: LongInt;

begin
  if not OpenExeFile(lExe,aFileName) then
    Fail('Cannot open '+aFileName);
  Result:=FindExeSection(lExe,'.debug_line',lOfs,lLen);
  CloseExeFile(lExe);
end;


var
  lInfo: dl_info;
  lExe: TExeFile;
  lLibrary, lDebugFile: AnsiString;
  lFunc, lSource: ShortString;
  lLine: LongInt;

begin
  if dladdr(LibProcAddress(),@lInfo)=0 then
    Fail('Library not found');
  lLibrary:=lInfo.dli_fname;
  if HasLineInfo(lLibrary) then
    Fail('Debug info in '+lLibrary);
  if not OpenExeFile(lExe,lLibrary) then
    Fail('Cannot open '+lLibrary);
  if not ReadDebugLink(lExe,lDebugFile) then
    Fail('No debug file for '+lLibrary);
  CloseExeFile(lExe);
  if not HasLineInfo(lDebugFile) then
    Fail('No debug info in '+lDebugFile);
  if not GetLineInfo(CodePtrUInt(LibProcAddress())+1,lFunc,lSource,lLine) then
    Fail('No line info for LibProc');
  if (ExtractFileName(lSource)<>'tw33065a.pp') or (lLine<12) or (lLine>16) then
    Fail('LibProc: '+lSource+':'+IntToStr(lLine));
end.
