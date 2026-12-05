{ %target=win32,win64,linux,darwin }
{ %result=217 }
{ an exception that leaves a thread function ends the program through the run
  time library's report, with exit code 217 }
program tthreadraise;

{$mode objfpc}

uses
{$ifdef unix}
  cthreads,
{$endif}
  sysutils;

function RaiseInThread(aParam: Pointer): PtrInt;
begin
  raise Exception.Create('raised in a thread function');
end;

var
  lThread: TThreadHandle;
begin
  lThread:=BeginThread(@RaiseInThread,nil);
  if lThread=TThreadHandle(0) then
    halt(2);
  WaitForThreadTerminate(lThread,10000);
  writeln('the program was not ended by the exception in the thread');
  halt(1);
end.
