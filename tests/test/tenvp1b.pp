{ %target=linux,freebsd }
{ %skiptarget=$nosharedlib }
{ %needlibrary }
{ %delfiles=tenvp1a }

{ a library reads the environment its host grew after loading it, also from a new thread }
program tenvp1b;

{$mode objfpc}{$H+}

uses
  cthreads, SysUtils, dynlibs;

function setenv(name, value: PAnsiChar; overwrite: longint): longint; cdecl; external 'c';

var
  check: function: longint; cdecl;
  lib: TLibHandle;
  i: longint;
  res: longint;

function run(p: pointer): ptrint;

begin
  run:=check();
end;

begin
  setenv('TENVP1_FIRST','1',1);
  lib:=LoadLibrary('./libtenvp1a.so');
  if lib=NilHandle then
    begin
      writeln('libtenvp1a.so not loaded');
      halt(10);
    end;
  pointer(check):=GetProcAddress(lib,'check');
  if not assigned(check) then
    begin
      writeln('check not found in libtenvp1a.so');
      halt(11);
    end;
  for i:=1 to 1000 do
    setenv(PAnsiChar('TENVP1_'+IntToStr(i)),'1',1);
  res:=WaitForThreadTerminate(BeginThread(@run),0);
  if res<>0 then
    begin
      writeln('check from a new thread failed with ',res);
      halt(res);
    end;
  res:=check();
  if res<>0 then
    begin
      writeln('check from the main thread failed with ',res);
      halt(res+3);
    end;
  writeln('ok');
end.
