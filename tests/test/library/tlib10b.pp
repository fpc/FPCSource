{ %target=win32,win64,linux,darwin,freebsd,android }
{ %needlibrary }

{ a library does not change the rounding mode of a thread of the program that calls it for the first time;
  a thread that it starts has the settings that the program had when it loaded the library }
program tlib10b;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cthreads,
{$endif unix}
  sysutils, math, dynlibs;

const
  LibName = {$ifdef unix}'libtlib10a.'{$else}'tlib10a.'{$endif}+SharedSuffix;

type
  TTouch = function: longint;
  TTenthOfThread = function: double;

var
  Touch: TTouch = nil;
  Ready, Failed: longint;
  One: double = 1;
  Three: double = 3;

function Call(p: pointer): ptrint;
var
  before, after: double;
begin
  Result:=0;
  SetRoundMode(rmUp);
  InterlockedIncrement(Ready);
  while not assigned(Touch) do
    Sleep(1);
  before:=One/Three;
  if Touch()<>1 then
    halt(2);
  after:=One/Three;
  if after<>before then
    begin
      writeln('the rounding mode of the thread that was started ',PAnsiChar(p),' the library was loaded has changed');
      InterlockedIncrement(Failed);
    end;
end;

var
  thread: TThreadID;
  h: TLibHandle;
  tenth: double;
begin
  thread:=BeginThread(@Call,PAnsiChar('before'));
  while Ready=0 do
    Sleep(1);
  SetRoundMode(rmDown);
  h:=LoadLibrary(ExtractFilePath(ParamStr(0))+LibName);
  if h=NilHandle then
    halt(1);
  Touch:=TTouch(GetProcAddress(h,'Touch'));
  if not assigned(Touch) or not assigned(GetProcAddress(h,'TenthOfThread')) then
    halt(4);
  WaitForThreadTerminate(thread,0);
  WaitForThreadTerminate(BeginThread(@Call,PAnsiChar('after')),0);
  tenth:=TTenthOfThread(GetProcAddress(h,'TenthOfThread'))();
  if pint64(@tenth)^<>$3FB9999999999999 then
    begin
      writeln('a thread of the library has another rounding mode: ',HexStr(pint64(@tenth)^,16));
      InterlockedIncrement(Failed);
    end;
  if Failed<>0 then
    halt(3);
  writeln('ok');
end.
