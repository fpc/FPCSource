{ %target=win32,win64 }
{ An exception that no handler catches, raised by a finally block that runs
  while another exception that no handler catches leaves it: the exception
  reported is the second one, and the first one is destroyed once, before the
  second one is reported. }
program texchandlerlife3;

{$mode objfpc}{$H+}

uses
  SysUtils;

type
  TTracked = class(Exception)
    Id: longint;
    constructor Create(aId: longint);
    destructor Destroy; override;
  end;

var
  Destroyed: array[1..2] of longint;
  Failures: longint = 0;
  FinallyRan: boolean = false;

constructor TTracked.Create(aId: longint);
begin
  inherited Create('tracked ' + IntToStr(aId));
  Id := aId;
end;

destructor TTracked.Destroy;
begin
  inc(Destroyed[Id]);
  inherited Destroy;
end;

procedure Check(aCond: boolean; const aWhat: string);
begin
  if not aCond then
  begin
    writeln('FAIL: ', aWhat);
    inc(Failures);
  end;
end;

procedure Report(aObj: TObject; aAddr: CodePointer; aFrameCount: longint; aFrames: PCodePointer);
begin
  Check(FinallyRan, 'the finally block did not run');
  Check(Destroyed[2] = 0, 'the reported exception is destroyed before it is reported');
{$if defined(FPC_USE_WIN32_SEH) or defined(FPC_USE_WIN64_SEH) or (defined(win64) and defined(cpuaarch64))}
  { with Windows' structured exception handling only: without it the generic
    exception code reports before it destroys the abandoned exception }
  Check(Destroyed[1] = 1, 'the abandoned exception is not destroyed once before the other one is reported');
{$endif}
  Check((Destroyed[2] = 0) and (aObj is TTracked) and (TTracked(aObj).Id = 2),
    'the exception reported is not the one the finally block raised');
  if Failures = 0 then
    writeln('ok');
  halt(Failures);
end;

begin
  ExceptProc := @Report;
  try
    raise TTracked.Create(1);
  finally
    FinallyRan := true;
    raise TTracked.Create(2);
  end;
  writeln('FAIL: no exception was reported');
  halt(100);
end.
