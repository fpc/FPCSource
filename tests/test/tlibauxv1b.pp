{ %target=linux }
{ %skiptarget=$nosharedlib }
{ %needlibrary }
{ %delfiles=tlibauxv1a }

{ a library starts and makes system calls when its host cleared or grew the environment before loading it }
program tlibauxv1b;

{$mode objfpc}{$H+}

uses
  SysUtils, dynlibs;

function setenv(name, value: PAnsiChar; overwrite: longint): longint; cdecl; external 'c';
function clearenv: longint; cdecl; external 'c';

procedure CheckLibrary(aCode: longint);

var
  lLib: TLibHandle;
  lProcessID: function: longint; cdecl;

begin
  lLib:=LoadLibrary(ExtractFilePath(ParamStr(0))+'libtlibauxv1a.so');
  if lLib=NilHandle then
    begin
      writeln('libtlibauxv1a.so not loaded');
      halt(aCode);
    end;
  pointer(lProcessID):=GetProcAddress(lLib,'LibProcessID');
  if not assigned(lProcessID) then
    begin
      writeln('LibProcessID not found');
      halt(aCode+1);
    end;
  if lProcessID()<>longint(GetProcessID) then
    begin
      writeln('the library gets another process id');
      halt(aCode+2);
    end;
  UnloadLibrary(lLib);
end;


var
  i, res: longint;

begin
  if ParamStr(1)='grown' then
    begin
      for i:=1 to 1000 do
        setenv(PAnsiChar('TLIBAUXV1_'+IntToStr(i)),'1',1);
      CheckLibrary(10);
      halt(0);
    end;
  res:=ExecuteProcess(ParamStr(0),['grown']);
  if res<>0 then
    begin
      writeln('loading after the environment grew failed with ',res);
      halt(res);
    end;
  clearenv;
  CheckLibrary(20);
  writeln('ok');
end.
