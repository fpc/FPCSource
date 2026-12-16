{ %target=win32,win64 }
{ Without SysUtils a system exception has no exception object. When one that a
  finally block raises reaches the outermost handler while a Pascal exception
  leaves that block, the Pascal exception is destroyed once before the program
  halts with the system exception's run-time error -- also when its destructor
  raises and catches an exception, and raises one that leaves it. }
program texchandlerlife4;

{$mode objfpc}

{$if defined(FPC_USE_WIN32_SEH) or defined(FPC_USE_WIN64_SEH) or (defined(win64) and defined(cpuaarch64))}
  {$define USE_WIN_SEH}
{$endif}

uses
  Windows;

type
  TTracked = class
    destructor Destroy; override;
  end;

var
  Destroyed: longint = 0;
  OldExitProc: CodePointer;

destructor TTracked.Destroy;
begin
  inc(Destroyed);
  try
    raise TObject.Create;
  except
  end;
  inherited Destroy;
  raise TObject.Create;
end;

procedure CheckAtExit;
begin
  ExitProc:=OldExitProc;
  { the run-time error of the system exception, an external exception (255) }
  if (ExitCode<>255) or (ErrorCode<>255) then
  begin
    writeln('FAIL: exit code ', ExitCode, ', error code ', ErrorCode, ' instead of the run-time error 255');
    if ExitCode=0 then
      ExitCode:=3;
    exit;
  end;
{$ifdef USE_WIN_SEH}
  if Destroyed<>1 then
  begin
    writeln('FAIL: the abandoned exception was destroyed ', Destroyed, ' times');
    ExitCode:=1;
    exit;
  end;
{$endif}
  ErrorAddr:=nil;
  writeln('ok');
  ExitCode:=0;
end;

begin
  OldExitProc:=ExitProc;
  ExitProc:=CodePointer(@CheckAtExit);
  try
    raise TTracked.Create;
  finally
    RaiseException($E0001234, 0, 0, nil);
  end;
  writeln('FAIL: the program went on');
  halt(2);
end.
