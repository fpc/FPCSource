{ %target=linux }
{ %skiptarget=$nosharedlib }
{ %needlibrary }
{ %delfiles=tlibparam1a }

{ library parameters stop at a nil entry of argv shortened by the host, issue #20752;
  a library gets the environment, and starts, also where the C library passes it no
  parameters (musl): it has no program parameters then }
program tlibparam1b;

{$mode objfpc}{$h+}

uses
  SysUtils, DynLibs;

type
  TLibParamCount = function: Longint; cdecl;
  TLibParamStr = procedure(aIndex: Longint; aBuf: PAnsiChar; aSize: Longint); cdecl;
  TLibEnvIs = function(aName, aValue: PAnsiChar): Longint; cdecl;

function clearenv: Longint; cdecl; external 'c';

// Whether the C library is the one that passes parameters to the start routine of a library
function HasGnuLibc: Boolean;

var
  lLib: TLibHandle;

begin
  Result:=False;
  { musl takes this name for itself }
  lLib:=LoadLibrary('libc.so.6');
  if lLib=NilHandle then
    exit;
  Result:=Assigned(GetProcedureAddress(lLib,'gnu_get_libc_version'));
  UnloadLibrary(lLib);
end;


// Check that the library sees the environment of the program
procedure CheckEnvironment(aLib: TLibHandle);

var
  lCount: TLibParamCount;
  lIs: TLibEnvIs;
  lIndex, lPos: Longint;
  lName: AnsiString;

begin
  lCount:=TLibParamCount(GetProcedureAddress(aLib,'LibEnvCount'));
  lIs:=TLibEnvIs(GetProcedureAddress(aLib,'LibEnvIs'));
  if not (Assigned(lCount) and Assigned(lIs)) then
    halt(3);
  if lCount()<>GetEnvironmentVariableCount then
    halt(21);
  for lIndex:=1 to GetEnvironmentVariableCount do
    begin
    lName:=GetEnvironmentString(lIndex);
    lPos:=Pos('=',lName);
    if lPos<2 then
      continue;
    SetLength(lName,lPos-1);
    if lIs(PAnsiChar(lName),PAnsiChar(GetEnvironmentVariable(lName)))=0 then
      halt(22);
    end;
end;


// Load the library after the C library's environment was cleared
procedure CheckNoEnvironment;

var
  lLib: TLibHandle;
  lCount: TLibParamCount;

begin
  if clearenv<>0 then
    halt(30);
  lLib:=LoadLibrary(ExtractFilePath(ParamStr(0))+'libtlibparam1a.so');
  if lLib=NilHandle then
    halt(2);
  lCount:=TLibParamCount(GetProcedureAddress(lLib,'LibEnvCount'));
  if not Assigned(lCount) then
    halt(3);
  if lCount()<>0 then
    halt(31);
  UnloadLibrary(lLib);
end;


// Load the library after shortening argv to one parameter and check what it sees
procedure CheckLibrary;

var
  lLib: TLibHandle;
  lCount: TLibParamCount;
  lStr, lSysStr: TLibParamStr;
  lExpected: Longint;
  lFirst: AnsiString;
  lBuf: array[0..255] of AnsiChar;

begin
  argv[2]:=nil;
  lLib:=LoadLibrary(ExtractFilePath(ParamStr(0))+'libtlibparam1a.so');
  if lLib=NilHandle then
    halt(2);
  lCount:=TLibParamCount(GetProcedureAddress(lLib,'LibParamCount'));
  lStr:=TLibParamStr(GetProcedureAddress(lLib,'LibParamStr'));
  lSysStr:=TLibParamStr(GetProcedureAddress(lLib,'LibSysParamStr'));
  if not (Assigned(lCount) and Assigned(lStr) and Assigned(lSysStr)) then
    halt(3);
  if HasGnuLibc then
    begin
    lExpected:=1;
    lFirst:='a';
    end
  else
    begin
    lExpected:=0;
    lFirst:='';
    end;
  if lCount()<>lExpected then
    halt(11);
  lStr(0,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>Copy(ParamStr(0),1,SizeOf(lBuf)-1) then
    halt(16);
  lSysStr(0,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>Copy(ParamStr(0),1,SizeOf(lBuf)-1) then
    halt(17);
  lStr(1,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>lFirst then
    halt(12);
  lStr(2,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>'' then
    halt(13);
  lSysStr(1,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>lFirst then
    halt(14);
  lSysStr(2,@lBuf[0],SizeOf(lBuf));
  if StrPas(PAnsiChar(@lBuf[0]))<>'' then
    halt(15);
  CheckEnvironment(lLib);
  UnloadLibrary(lLib);
end;


var
  lExitCode: Integer;

begin
  if ParamCount=3 then
    CheckLibrary
  else if ParamCount=1 then
    CheckNoEnvironment
  else
    begin
    lExitCode:=ExecuteProcess(ParamStr(0),['a','b','c']);
    if lExitCode<>0 then
      halt(lExitCode);
    lExitCode:=ExecuteProcess(ParamStr(0),['a']);
    if lExitCode<>0 then
      halt(lExitCode);
    writeln('ok');
    end;
end.
