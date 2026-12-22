{ %target=android }
{ %opt=-O- }

{ The frames of the main program must lie inside the stack bounds of the system
  unit. Otherwise an exception has no stack trace, or the stack check reports a
  false overflow. Android starts each process with its stack at a random address,
  so the program runs itself many times }
program tandroidstack1;

{$mode objfpc}
{$M 65536}

uses
  SysUtils;

const
  Runs = 50;

procedure Raiser;
begin
  raise TObject.Create;
end;

{$push}
{$S+}
{ Uses a small part of the stack; a false overflow ends the program }
procedure UseStack;
var
  lBuf: array[0..10239] of byte;
begin
  FillChar(lBuf, SizeOf(lBuf), 1);
  if lBuf[High(lBuf)]<>1 then
    halt(10);
end;
{$pop}

procedure CheckBounds;
var
  lLocal: longint;
begin
  if (@lLocal>=StackTop) or (@lLocal<=StackBottom) then
    halt(11);
{$ifndef cputhumb}
  { Thumb-1 code cannot walk the stack }
  try
    Raiser;
  except
    if ExceptFrameCount<2 then
      halt(12);
  end;
{$endif}
  UseStack;
end;

var
  lRun, lCode, lFailed: longint;
begin
  if ParamCount>0 then
    begin
      CheckBounds;
      halt(0);
    end;
  lFailed:=0;
  for lRun:=1 to Runs do
    begin
      lCode:=ExecuteProcess(ParamStr(0), ['check']);
      if lCode<>0 then
        begin
          writeln('run ', lRun, ': exit code ', lCode);
          inc(lFailed);
        end;
    end;
  if lFailed<>0 then
    begin
      writeln(lFailed, ' of ', Runs, ' runs failed');
      halt(1);
    end;
  writeln('ok');
end.
