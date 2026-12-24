{ %target=linux,android,darwin,freebsd }

{ the destructor of another thread-specific key uses a thread variable after
  cthreads has released the ones of the thread: they begin anew }
program tthreadkey1;

{$mode objfpc}

uses
  uthreadkey1, cthreads;

{ a build that keeps thread variables in sections does not release them }
procedure CheckSeen(Code: longint);
begin
  if (Seen<>5) and (Seen<>8) then
    halt(Code);
end;

threadvar
  Own: longint;

{ a thread of another library can end like one of the program }
procedure EndForeign;
begin
  Own:=1;
  EndThread(0);
end;

procedure SetForeign;
begin
  SetKey;
end;

function Run(Param: pointer): ptrint;
begin
  SetKey;
  Run:=0;
end;

var
  i: longint;
begin
  for i:=1 to 5 do
    begin
      WaitForThreadTerminate(BeginThread(@Run),0);
      if Runs<>i then
        halt(1);
      CheckSeen(2);
    end;
  for i:=6 to 10 do
    begin
      RunForeign(@SetForeign,false);
      if Runs<>i then
        halt(3);
      CheckSeen(4);
      RunForeign(@EndForeign,true);
    end;
  writeln('ok');
end.
