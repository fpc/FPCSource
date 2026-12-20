{ %CPU=x86_64 }
{ %TARGET=win64 }
{ A routine whose locals span several pages touches each page before it moves
  the stack pointer, so that a stack overflow raised by one of those touches
  reaches the code that called it as EStackOverflow. }
program tw41939;

{$mode objfpc}
{ each thread commits one page of its stack when it starts }
{$MINSTACKSIZE 4096}

uses
  sysutils;

type
  TStackFunc = function(a: longint): longint;

var
  gFunc: TStackFunc;
  gResult: string;

{ 16 KB of locals: one touch per page }
function Short(a: longint): longint;
var
  l: array[0..4095] of longint;
begin
  { the lowest address first: it faults if the pages above it were not
    touched }
  Volatile(l[0]) := a;
  Volatile(l[High(l)]) := a;
  Result := l[0] + l[High(l)];
end;

{ 16 KB of locals in each call, until the stack overflows in a touch }
function ShortDeep(a: longint): longint;
var
  l: array[0..4095] of longint;
begin
  Volatile(l[0]) := a;
  Volatile(l[High(l)]) := a;
  if a > 0 then
    Result := ShortDeep(a - 1) + l[0]
  else
    Result := l[High(l)];
end;

{ 64 KB of locals: the touches in a loop }
function Loop(a: longint): longint;
var
  l: array[0..16383] of longint;
begin
  Volatile(l[0]) := a;
  Volatile(l[High(l)]) := a;
  Result := l[0] + l[High(l)];
end;

{ 1 MB of locals, more than the thread's stack }
function Overflow(a: longint): longint;
var
  l: array[0..262143] of longint;
begin
  Volatile(l[0]) := a;
  Volatile(l[High(l)]) := a;
  Result := l[0] + l[High(l)];
end;

function TestThread(p: pointer): ptrint;
begin
  try
    gResult := IntToStr(gFunc(31));
  except
    on E: TObject do
      gResult := E.ClassName;
  end;
  Result := 0;
end;

{ calls aFunc in a new thread with a stack of aStack bytes reserved }
procedure Run(aFunc: TStackFunc; const aName: string; aStack: ptruint;
  const aWanted: string; aCode: longint);
var
  lThread, lHandle: TThreadID;
begin
  gFunc := aFunc;
  gResult := 'not run';
  lHandle := BeginThread(nil, aStack, @TestThread, nil,
    STACK_SIZE_PARAM_IS_A_RESERVATION, lThread);
  if lHandle = 0 then
    begin
      writeln(aName, ': the thread was not created');
      halt(9);
    end;
  WaitForThreadTerminate(lHandle, -1);
  CloseThread(lHandle);
  if gResult <> aWanted then
    begin
      writeln(aName, ': ', gResult, ', wanted ', aWanted);
      halt(aCode);
    end;
end;

begin
  Run(@Short, 'Short', 1024 * 1024, '62', 1);
  Run(@Loop, 'Loop', 1024 * 1024, '62', 2);
  Run(@Overflow, 'Overflow', 256 * 1024, 'EStackOverflow', 3);
  Run(@ShortDeep, 'ShortDeep', 256 * 1024, 'EStackOverflow', 4);
  writeln('ok');
end.
