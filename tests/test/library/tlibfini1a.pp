{ %target=darwin }
{ %cpu=aarch64 }
{ %needlibrary }
{ %norun }
{ %neededafter }

{ a library with its own run time library, loaded by the program of
  tlibfini1b.pp; its finalization counts its runs in the program, once
  watch was called, and writes a line; its initialization registers a C exit
  handler for this image, as a C++ library's static object does, which writes
  a line }
library tlibfini1a;

{$mode objfpc}

uses
  baseunix;

const
  done: array[0..20] of AnsiChar = 'tlibfini1a finalized'#10;
  handled: array[0..18] of AnsiChar = 'tlibfini1a handler'#10;

type
  TExitHandler = procedure(arg: pointer); cdecl;

function cxa_atexit(func: TExitHandler; arg, dso: pointer): longint; cdecl; external 'c' name '__cxa_atexit';

var
  count: plongint;
  { the Mach-O header of this library }
  dsohandle: record end; external name '___dso_handle';

procedure exithandler(arg: pointer); cdecl;
begin
  fpwrite(1,@handled,sizeof(handled));
end;

procedure watch(p: plongint); cdecl;
begin
  count:=p;
end;

procedure fail; cdecl;
begin
  RunError(201);
end;

const
  late: array[0..15] of AnsiChar = 'tlibfini1a late'#10;
  pending: array[0..18] of AnsiChar = 'tlibfini1a pending'#10;
  queued: array[0..17] of AnsiChar = 'tlibfini1a queued'#10;

var
  failedlate: boolean;

procedure lateexit;
begin
  fpwrite(1,@late,sizeof(late));
end;

{ a run-time error; the finalization then assigns an exit procedure, which
  is pending once the halt's own exit procedures have run }
procedure faillate; cdecl;
begin
  failedlate:=true;
  RunError(201);
end;

type
  ELeaveHalt = class
  end;

procedure leave;
begin
  raise ELeaveHalt.Create;
end;

{ halts, and leaves the halt from its exit procedure by an exception before
  any unit is finalized: 1 once that exception is caught; a halt that went on
  ends the process with 10 }
function haltleft: longint; cdecl;
begin
  haltleft:=0;
  ExitProc:=@leave;
  try
    Halt(10);
  except
    on ELeaveHalt do
      haltleft:=1;
  end;
end;

exports
  watch,
  fail,
  faillate,
  haltleft;

initialization
  cxa_atexit(@exithandler,nil,@dsohandle);
finalization
  if assigned(count) then
    inc(count^);
  fpwrite(1,@done,sizeof(done));
  { buffered: as in a program, nothing flushes Output after the finalization;
    the "queued" line, written directly, says the line is in the buffer }
  writeln('tlibfini1a buffered');
  if TextRec(Output).BufPos>0 then
    fpwrite(1,@queued,sizeof(queued));
  if failedlate then
    begin
      ExitProc:=@lateexit;
      if ExitProc=CodePointer(@lateexit) then
        fpwrite(1,@pending,sizeof(pending));
    end;
end.
