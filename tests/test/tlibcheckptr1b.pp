{ %needlibrary }
{ %target=linux }
{ %delfiles=tlibcheckptr1a }

{ Gives a library that was compiled with pointer checks the address of a
  variable on the main thread's stack, on the main thread and on another
  thread. Both are valid pointers }
program tlibcheckptr1b;

{$mode objfpc}

uses
  cthreads,
  dynlibs;

type
  TReadIt = function(aValue: plongint): longint; cdecl;

var
  gRead: TReadIt;
  gPointer: plongint;
  gResult: longint;

function ThreadMain(aParam: pointer): ptrint;
begin
  { heaptrc takes only addresses above the current frame for stack addresses.
    Linux places the main thread's stack above the others, an emulator may not }
  if ptruint(gPointer)>ptruint(get_frame) then
    gResult:=gRead(gPointer)
  else
    begin
      writeln('the main stack is below this one: not tested');
      gResult:=42;
    end;
  ThreadMain:=0;
end;

procedure Run;
var
  lValue: longint;
  lLib: TLibHandle;
  lThread: TThreadID;
begin
  lValue:=42;
  gPointer:=@lValue;
  lLib:=LoadLibrary('./libtlibcheckptr1a.so');
  if lLib=NilHandle then
    begin
      writeln('Library load failed');
      halt(1);
    end;
  gRead:=TReadIt(GetProcAddress(lLib,'ReadIt'));
  if not assigned(gRead) then
    begin
      writeln('ReadIt not found');
      halt(2);
    end;
  if gRead(gPointer)<>42 then
    halt(3);
  writeln('main thread: ok');
  flush(output);
  lThread:=BeginThread(@ThreadMain,nil);
  if lThread=TThreadID(0) then
    begin
      writeln('BeginThread failed');
      halt(4);
    end;
  if WaitForThreadTerminate(lThread,0)<>0 then
    halt(5);
  if gResult<>42 then
    halt(6);
  writeln('ok');
end;

begin
  Run;
end.
