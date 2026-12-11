{ %OPT=-Ct }
{ %skipcpu=jvm,i8086,avr,z80 }
{ %skiptarget=win32,win64,embedded,msdos,msxdos,win16,amstradcpc,nativent,netware,netwlibc }

{ A stack overflow caught as an exception does not switch stack checking off:
  the next overflow is caught as well, on the same thread or on another one,
  and the cleanup an overflow unwinds runs without reporting a second one,
  also while another thread runs checked code }

program tstackcheck1;

{$mode objfpc}

uses
{$if defined(amiga) or defined(aros) or defined(morphos)}
  athreads,
{$elseif defined(unix)}
  cthreads,
{$endif}
  sysutils;

var
  entered, unwound, failures: longint;
{$ifdef FPC_HAS_FEATURE_THREADING}
  syncdeep, deepreached, shallowdone: boolean;
  evdeep, evshallow: PRTLEvent;
  threadrow: string;
  id6: TThreadID;
{$endif FPC_HAS_FEATURE_THREADING}

procedure TouchBig(n: longint);
var
  b: array[0..2047] of byte;
begin
  fillchar(b,sizeof(b),n and 255);
end;

procedure Touch(n: longint);
var
  b: array[0..15] of byte;
begin
  fillchar(b,sizeof(b),n and 255);
  TouchBig(b[n and 15]);
end;

function DepthLimit: longint;
begin
  { every frame of the recursions below holds at least 256 bytes, so an
    overflow is reported before this depth; past it, no check fired }
  result:=StackLength div 256+1000;
end;

function Recurse(n, limit: longint): longint;
var
  buf: array[0..255] of byte;
begin
  if n>limit then
    begin
      writeln('no stack overflow reported within ',limit,' calls');
      halt(3);
    end;
  fillchar(buf,sizeof(buf),n and 255);
  result:=Recurse(n+1,limit)+buf[n and 255];
end;

function RecurseFinally(n, limit: longint): longint;
var
  buf: array[0..255] of byte;
begin
  if n>limit then
    begin
      writeln('no stack overflow reported within ',limit,' calls');
      halt(3);
    end;
  inc(entered);
  fillchar(buf,sizeof(buf),n and 255);
  try
    result:=RecurseFinally(n+1,limit)+buf[n and 255];
  finally
{$ifdef FPC_HAS_FEATURE_THREADING}
    { the innermost cleanup lets the main thread run checked code first }
    if syncdeep then
      begin
        syncdeep:=false;
        deepreached:=true;
        RTLEventSetEvent(evdeep);
        RTLEventWaitFor(evshallow,60000);
        if not shallowdone then
          begin
            writeln('row ',threadrow,': the main thread did not answer');
            halt(4);
          end;
      end;
{$endif FPC_HAS_FEATURE_THREADING}
    Touch(n);
    inc(unwound);
  end;
end;

procedure Fail(const row, msg: string);
begin
  writeln('row ',row,': ',msg);
  inc(failures);
end;

procedure Overflow(const row: string);
begin
  try
    Recurse(0,DepthLimit);
    Fail(row,'no exception');
  except
    on E: EStackOverflow do
      writeln('row ',row,': ok');
    on E: Exception do
      Fail(row,'unexpected '+E.ClassName);
  end;
  Flush(Output);
end;

procedure OverflowFinally(const row: string);
begin
  entered:=0;
  unwound:=0;
  try
    RecurseFinally(0,DepthLimit);
    Fail(row,'no exception');
  except
    on E: EStackOverflow do
      if (entered=0) or (unwound<>entered) then
        Fail(row,'unwound '+IntToStr(unwound)+' of '+IntToStr(entered))
      else
        writeln('row ',row,': ok');
    on E: Exception do
      Fail(row,'unexpected '+E.ClassName);
  end;
  Flush(Output);
end;

{$ifdef FPC_HAS_FEATURE_THREADING}
function ThreadOverflow(p: pointer): ptrint;
begin
  Overflow(threadrow+'a');
  Overflow(threadrow+'b');
  result:=0;
end;

function ThreadOverflowFinally(p: pointer): ptrint;
begin
  OverflowFinally(threadrow);
  result:=0;
end;

function StartThread(func: TThreadFunc): TThreadID;
begin
  result:=BeginThread(func,nil);
  if result=TThreadID(0) then
    begin
      writeln('row ',threadrow,': no thread started');
      halt(5);
    end;
end;

procedure RunThread(func: TThreadFunc);
var
  id: TThreadID;
begin
  id:=StartThread(func);
  WaitForThreadTerminate(id,0);
  CloseThread(id);
end;
{$endif FPC_HAS_FEATURE_THREADING}

begin
{$if not defined(FPC_HAS_FEATURE_STACKCHECK) or defined(CPULLVM)}
  { no generic stack check is emitted here }
  writeln('skipped');
  exit;
{$endif}
  failures:=0;
  Overflow('1');
  Overflow('2');
  OverflowFinally('3');
  Overflow('4');
{$ifdef FPC_HAS_FEATURE_THREADING}
  { a second thread overflows twice, then this thread does again }
  threadrow:='5';
  RunThread(@ThreadOverflow);
  Overflow('5c');
  { while a second thread runs the cleanup of its overflow, this thread runs
    checked code: the second thread's cleanup reports no second overflow }
  evdeep:=RTLEventCreate;
  evshallow:=RTLEventCreate;
  syncdeep:=true;
  deepreached:=false;
  shallowdone:=false;
  threadrow:='6';
  id6:=StartThread(@ThreadOverflowFinally);
  RTLEventWaitFor(evdeep,60000);
  if not deepreached then
    begin
      writeln('row 6: the second thread did not reach its cleanup');
      halt(4);
    end;
  Touch(0);
  shallowdone:=true;
  RTLEventSetEvent(evshallow);
  WaitForThreadTerminate(id6,0);
  CloseThread(id6);
  RTLEventDestroy(evshallow);
  RTLEventDestroy(evdeep);
{$endif FPC_HAS_FEATURE_THREADING}
  if failures<>0 then
    halt(1);
end.
