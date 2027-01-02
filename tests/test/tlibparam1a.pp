{ %target=linux,darwin }
{ %skiptarget=$nosharedlib }
{ %norun }

{ library part of tlibparam1b, issue #20752, and of tlibparam1c }
library tlibparam1a;

{$mode objfpc}{$h+}

uses
  SysUtils;

// Return the parameter count seen by the library
function LibParamCount: Longint; cdecl;

begin
  Result:=ParamCount;
end;


// Copy ObjPas.ParamStr(aIndex) as seen by the library into aBuf
procedure LibParamStr(aIndex: Longint; aBuf: PAnsiChar; aSize: Longint); cdecl;

begin
  StrPLCopy(aBuf,ParamStr(aIndex),aSize-1);
end;


// Copy System.ParamStr(aIndex) as seen by the library into aBuf
procedure LibSysParamStr(aIndex: Longint; aBuf: PAnsiChar; aSize: Longint); cdecl;

begin
  StrPLCopy(aBuf,System.ParamStr(aIndex),aSize-1);
end;


// Return the number of environment variables seen by the library
function LibEnvCount: Longint; cdecl;

begin
  Result:=GetEnvironmentVariableCount;
end;


// Return 1 if the library sees the environment variable aName with the value aValue
function LibEnvIs(aName, aValue: PAnsiChar): Longint; cdecl;

begin
  Result:=Ord(GetEnvironmentVariable(AnsiString(aName))=AnsiString(aValue));
end;


exports
  LibParamCount, LibParamStr, LibSysParamStr, LibEnvCount, LibEnvIs;

end.
