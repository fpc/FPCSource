{ %target=darwin }
{ %needlibrary }
{ %delfiles=tlibparam1a }

{ a library has the parameters of its program }
program tlibparam1c;

{$mode objfpc}{$h+}

uses
  SysUtils, DynLibs;

type
  TLibParamStr = procedure(aIndex: Longint; aBuf: PAnsiChar; aSize: Longint); cdecl;

var
  lLib: TLibHandle;
  lCount: function: Longint; cdecl;
  lStr, lSysStr: TLibParamStr;
  lIndex: Longint;
  lBuf: array[0..255] of AnsiChar;

begin
  if ParamCount=0 then
    halt(ExecuteProcess(ParamStr(0),['a','b c']));
  lLib:=LoadLibrary(ExtractFilePath(ParamStr(0))+'libtlibparam1a.'+SharedSuffix);
  if lLib=NilHandle then
    halt(2);
  Pointer(lCount):=GetProcedureAddress(lLib,'LibParamCount');
  Pointer(lStr):=GetProcedureAddress(lLib,'LibParamStr');
  Pointer(lSysStr):=GetProcedureAddress(lLib,'LibSysParamStr');
  if not (Assigned(lCount) and Assigned(lStr) and Assigned(lSysStr)) then
    halt(3);
  if lCount()<>ParamCount then
    halt(4);
  for lIndex:=0 to ParamCount do
    begin
      lStr(lIndex,@lBuf[0],SizeOf(lBuf));
      if PAnsiChar(@lBuf[0])<>Copy(ParamStr(lIndex),1,SizeOf(lBuf)-1) then
        halt(5);
      lSysStr(lIndex,@lBuf[0],SizeOf(lBuf));
      if PAnsiChar(@lBuf[0])<>Copy(ParamStr(lIndex),1,SizeOf(lBuf)-1) then
        halt(6);
    end;
  writeln('ok');
end.
