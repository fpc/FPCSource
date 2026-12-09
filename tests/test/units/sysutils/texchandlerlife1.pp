{ The exception an except block handles stays alive until an exception raised
  in that block has left it: a finally block inside the except block that reads
  it runs before it is destroyed. Each exception object is destroyed exactly
  once, and no entry is left in the exception object stack. }
program texchandlerlife1;

{$mode objfpc}{$H+}

{ the cases that need Windows' structured exception handling }
{$if defined(FPC_USE_WIN32_SEH) or defined(FPC_USE_WIN64_SEH) or (defined(win64) and defined(cpuaarch64))}
  {$define USE_WIN_SEH}
{$endif}

uses
  {$ifdef USE_WIN_SEH}Windows,{$endif}
  SysUtils;

type
  TTracked = class(Exception)
    Id: longint;
    RaiseInDestroy: boolean;
    constructor Create(aId: longint);
    destructor Destroy; override;
  end;

  { caught where an ordinary TTracked is not }
  TTrackedCaught = class(TTracked);

var
  Destroyed: array[1..3] of longint;
  Failures: longint = 0;
  FinallyRuns: longint;

constructor TTracked.Create(aId: longint);
begin
  inherited Create('tracked ' + IntToStr(aId));
  Id := aId;
end;

destructor TTracked.Destroy;
begin
  inc(Destroyed[Id]);
  inherited Destroy;
  if RaiseInDestroy then
    raise TTracked.Create(Id + 1);
end;

procedure Check(aCond: boolean; const aWhat: string);
begin
  if not aCond then
  begin
    writeln('FAIL: ', aWhat);
    inc(Failures);
  end;
end;

procedure Start;
begin
  FillChar(Destroyed, SizeOf(Destroyed), 0);
  FinallyRuns := 0;
end;

procedure Done(const aCase: string; aLast: longint);
var
  i: longint;
begin
  for i := 1 to aLast do
    Check(Destroyed[i] = 1, aCase + ': object ' + IntToStr(i) + ' destroyed ' + IntToStr(Destroyed[i]) + ' times');
  Check(RaiseList = nil, aCase + ': an exception entry is left');
end;

procedure LeaveExceptBlock;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        finally
          inc(FinallyRuns);
          Check(Destroyed[1] = 0, 'leave: the handled exception is destroyed before the finally');
        end;
    end;
  except
    on E2: TTracked do
    begin
      Check(E2.Id = 2, 'leave: wrong exception caught');
      Check(Destroyed[1] = 1, 'leave: the handled exception is not destroyed once it was left');
    end;
  end;
  Check(FinallyRuns = 1, 'leave: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('leave', 2);
end;

procedure LeaveBareExceptBlock;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      try
        raise TTracked.Create(2);
      finally
        inc(FinallyRuns);
        Check(Destroyed[1] = 0, 'bare except: the handled exception is destroyed before the finally');
      end;
    end;
  except
    on E2: TTracked do
      Check(E2.Id = 2, 'bare except: wrong exception caught');
  end;
  Check(FinallyRuns = 1, 'bare except: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('bare except', 2);
end;

procedure CaughtInsideExceptBlock;
begin
  Start;
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
    begin
      try
        try
          raise TTracked.Create(2);
        finally
          Check(Destroyed[1] = 0, 'caught inside: the handled exception is destroyed in the finally');
        end;
      except
        on E2: TTracked do
          Check(E2.Id = 2, 'caught inside: wrong exception caught');
      end;
      Check(Destroyed[1] = 0, 'caught inside: the handled exception is destroyed inside its block');
      Check(Destroyed[2] = 1, 'caught inside: the inner exception is not destroyed');
      Check(E.Id = 1, 'caught inside: the handled exception reads wrong');
    end;
  end;
  Done('caught inside', 2);
end;

procedure BareRaise;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        raise;
    end;
  except
    on E2: TTracked do
    begin
      Check(E2.Id = 1, 'bare raise: wrong exception caught');
      Check(Destroyed[1] = 0, 'bare raise: the exception raised again is destroyed while it is handled');
    end;
  end;
  Done('bare raise', 1);
end;

procedure AcquiredException;
var
  p: TObject;
begin
  Start;
  p := nil;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
      begin
        p := TObject(AcquireExceptionObject);
        try
          raise TTracked.Create(2);
        finally
          Check(Destroyed[1] = 0, 'acquired: the handled exception is destroyed before the finally');
        end;
      end;
    end;
  except
    on E2: TTracked do
      Check(E2.Id = 2, 'acquired: wrong exception caught');
  end;
  Check(Destroyed[1] = 0, 'acquired: the acquired exception is destroyed');
  p.Free;
  Done('acquired', 2);
end;

procedure ExitThroughFinallyInner;
begin
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        except
          on E2: TTracked do
            exit;
        end;
    end;
  finally
    inc(FinallyRuns);
    Check(Destroyed[1] = 1, 'exit: the outer handled exception is not destroyed by the exit');
    Check(Destroyed[2] = 1, 'exit: the inner handled exception is not destroyed by the exit');
  end;
end;

procedure ExitThroughFinally;
begin
  Start;
  ExitThroughFinallyInner;
  Check(FinallyRuns = 1, 'exit: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('exit', 2);
end;

procedure BreakThroughFinally;
var
  i: longint;
begin
  Start;
  for i := 1 to 3 do
    try
      try
        raise TTracked.Create(i);
      except
        on E: TTracked do
          if E.Id = 2 then
            break;
      end;
    finally
      inc(FinallyRuns);
    end;
  Check(FinallyRuns = 2, 'break: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('break', 2);
end;

procedure ExitInsideOuterExceptBlockInner;
begin
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      try
        try
          raise TTracked.Create(2);
        except
          on E2: TTracked do
            exit;
        end;
      finally
        inc(FinallyRuns);
        Check(Destroyed[1] = 0, 'exit in outer: the outer handled exception is destroyed by the exit');
        Check(Destroyed[2] = 1, 'exit in outer: the inner handled exception is not destroyed by the exit');
      end;
  end;
end;

procedure ExitInsideOuterExceptBlock;
begin
  Start;
  ExitInsideOuterExceptBlockInner;
  Check(FinallyRuns = 1, 'exit in outer: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('exit in outer', 2);
end;

procedure ContinueInsideOuterExceptBlock;
var
  i: longint;
begin
  Start;
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      for i := 2 to 3 do
        try
          try
            raise TTracked.Create(i);
          except
            on E2: TTracked do
              continue;
          end;
        finally
          inc(FinallyRuns);
          Check(Destroyed[1] = 0, 'continue in outer: the outer handled exception is destroyed by the continue');
        end;
  end;
  Check(FinallyRuns = 2, 'continue in outer: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('continue in outer', 3);
end;

{ an exception leaves an inner except block and is caught inside the outer
  except block of the same routine: the outer one keeps its exception }
procedure LeaveInnerCaughtInOuter;
begin
  Start;
  try
    raise TTracked.Create(1);
  except
    on E1: TTracked do
    begin
      try
        try
          raise TTracked.Create(2);
        except
          on E2: TTracked do
            raise TTracked.Create(3);
        end;
      except
        on E3: TTracked do
        begin
          Check(E3.Id = 3, 'inner caught in outer: wrong exception caught');
          Check(Destroyed[2] = 1, 'inner caught in outer: the inner handled exception is not destroyed');
        end;
      end;
      Check(Destroyed[1] = 0, 'inner caught in outer: the outer handled exception is destroyed');
      Check(E1.Id = 1, 'inner caught in outer: the outer handled exception reads wrong');
    end;
  end;
  Done('inner caught in outer', 3);
end;

procedure LeaveTwoNestedExceptBlocks;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E1: TTracked do
        try
          try
            raise TTracked.Create(2);
          except
            on E2: TTracked do
              try
                raise TTracked.Create(3);
              finally
                Check(Destroyed[2] = 0, 'two nested: the inner handled exception is destroyed before its finally');
              end;
          end;
        finally
          Check(Destroyed[1] = 0, 'two nested: the outer handled exception is destroyed before its finally');
          Check(Destroyed[2] = 1, 'two nested: the inner handled exception is not destroyed once it was left');
        end;
    end;
  except
    on E3: TTracked do
      Check(E3.Id = 3, 'two nested: wrong exception caught');
  end;
  Done('two nested', 3);
end;

procedure LeaveFromCalledRoutineInner;
begin
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      try
        raise TTracked.Create(2);
      finally
        inc(FinallyRuns);
        Check(Destroyed[1] = 0, 'called routine: the handled exception is destroyed before the finally');
      end;
  end;
end;

procedure LeaveFromCalledRoutine;
begin
  Start;
  try
    LeaveFromCalledRoutineInner;
  except
    on E2: TTracked do
      Check(E2.Id = 2, 'called routine: wrong exception caught');
  end;
  Check(FinallyRuns = 1, 'called routine: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('called routine', 2);
end;

{ two live activations of the same except block: the exception leaving the
  younger one releases the younger one's exception, then the older one's }
procedure RecursiveInner(aDepth: longint);
begin
  try
    raise TTracked.Create(aDepth);
  except
    on E: TTracked do
      if aDepth = 1 then
        RecursiveInner(2)
      else
        try
          raise TTracked.Create(3);
        finally
          inc(FinallyRuns);
          Check(Destroyed[2] = 0, 'recursion: the younger handled exception is destroyed before its finally');
          Check(Destroyed[1] = 0, 'recursion: the older handled exception is destroyed before its finally');
        end;
  end;
end;

procedure Recursion;
begin
  Start;
  try
    RecursiveInner(1);
  except
    on E3: TTracked do
      Check(E3.Id = 3, 'recursion: wrong exception caught');
  end;
  Check(FinallyRuns = 1, 'recursion: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  Done('recursion', 3);
end;

{ an exception raised and caught inside the finally block that a leaving
  exception runs: the leaving one goes on }
procedure CaughtInsideFinally;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        finally
          try
            raise TTracked.Create(3);
          except
            on E3: TTracked do
              Check(E3.Id = 3, 'caught inside finally: wrong exception caught inside');
          end;
          Check(Destroyed[2] = 0, 'caught inside finally: the leaving exception is destroyed');
          Check(Destroyed[3] = 1, 'caught inside finally: the exception caught inside is not destroyed');
        end;
    end;
  except
    on E2: TTracked do
    begin
      Check(Destroyed[2] = 0, 'caught inside finally: the exception caught is destroyed');
      if Destroyed[2] = 0 then
        Check(E2.Id = 2, 'caught inside finally: wrong exception caught');
    end;
  end;
  Done('caught inside finally', 3);
end;

procedure ThirdFromFinally;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        finally
          Check(Destroyed[1] = 0, 'third: the handled exception is destroyed before the finally');
          raise TTracked.Create(3);
        end;
    end;
  except
    on E3: TTracked do
      Check(E3.Id = 3, 'third: wrong exception caught');
  end;
  Done('third', 3);
end;

procedure ExitThroughOwnFinally;
begin
  try
    exit;
  finally
    inc(FinallyRuns);
  end;
end;

procedure LocalUnwindInFinally;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        finally
          ExitThroughOwnFinally;
          Check(FinallyRuns = 1, 'local unwind: the finally of the exit did not run');
          Check(Destroyed[1] = 0, 'local unwind: the handled exception is destroyed before the finally');
        end;
    end;
  except
    on E2: TTracked do
    begin
      Check(Destroyed[2] = 0, 'local unwind: the exception caught is destroyed');
      if Destroyed[2] = 0 then
        Check(E2.Id = 2, 'local unwind: wrong exception caught');
    end;
  end;
  Done('local unwind', 2);
end;

{ a local unwind runs inside the finally block that the second exception runs,
  then that finally block raises a third exception, which is caught: the second
  one is abandoned }
procedure LocalUnwindThenThird;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        try
          raise TTracked.Create(2);
        finally
          ExitThroughOwnFinally;
          raise TTracked.Create(3);
        end;
    end;
  except
    on E3: TTracked do
      Check(E3.Id = 3, 'local unwind, third: wrong exception caught');
  end;
  Check(FinallyRuns = 1, 'local unwind, third: the finally of the exit ran ' + IntToStr(FinallyRuns) + ' times');
  Done('local unwind, third', 3);
end;

{ an exception's unwind runs a finally block in which a local unwind runs, then
  that finally block raises one that a younger frame catches: the first one is
  abandoned }
procedure LocalUnwindAbandonedInner;
begin
  try
    raise TTracked.Create(1);
  finally
    ExitThroughOwnFinally;
    raise TTrackedCaught.Create(2);
  end;
end;

procedure LocalUnwindAbandonedMiddle;
begin
  try
    LocalUnwindAbandonedInner;
  except
    on E2: TTrackedCaught do
      Check(Destroyed[2] = 0, 'local unwind, abandoned: the exception caught is destroyed');
  end;
end;

procedure LocalUnwindAbandoned;
begin
  Start;
  try
    LocalUnwindAbandonedMiddle;
  except
    on E1: TTracked do
      Check(false, 'local unwind, abandoned: the abandoned exception is caught');
  end;
  Check(FinallyRuns = 1, 'local unwind, abandoned: the finally of the exit ran ' + IntToStr(FinallyRuns) + ' times');
  Done('local unwind, abandoned', 2);
end;

{ a second exception leaves an except block, and a finally block its unwind
  runs raises a third one, caught by a frame younger than the one the second
  one unwinds to: the second one is abandoned }
procedure ReplacedInner;
begin
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      try
        raise TTracked.Create(2);
      finally
        Check(Destroyed[1] = 0, 'abandoned: the handled exception is destroyed before the finally');
        raise TTrackedCaught.Create(3);
      end;
  end;
end;

procedure ReplacedMiddle;
begin
  try
    ReplacedInner;
  except
    on E3: TTrackedCaught do
      Check(Destroyed[3] = 0, 'abandoned: the exception caught is destroyed');
  end;
end;

procedure ReplacedByCaughtInYoungerFrame;
begin
  Start;
  try
    ReplacedMiddle;
  except
    on E2: TTracked do
      Check(false, 'abandoned: the abandoned exception is caught');
  end;
  Done('abandoned', 3);
end;

{ the same, for an exception that no handler catches }
procedure UnhandledReplacedByCaught;
begin
  Start;
  try
    ReplacedInner;
  except
    on E3: TTrackedCaught do
      Check(Destroyed[3] = 0, 'abandoned unhandled: the exception caught is destroyed');
  end;
  Done('abandoned unhandled', 3);
end;

{$ifdef USE_WIN_SEH}
{ a system exception whose code is the one of an unwind made by the system;
  inside its handler another exception is raised and caught }
procedure NativeUnwindStatus;
begin
  Start;
  try
    try
      raise TTracked.Create(1);
    except
      on E: TTracked do
        RaiseException($C0000027, 0, 0, nil);
    end;
  except
    on E2: Exception do
    begin
      Check(Destroyed[1] = 1, 'native status: the handled exception is not destroyed once it was left');
      try
        raise TTracked.Create(2);
      except
        on E3: TTracked do
          Check(E3.Id = 2, 'native status: wrong exception caught');
      end;
      Check(ExceptObject = E2, 'native status: the system exception is no longer the one handled');
    end;
  end;
  Done('native status', 2);
end;

{ the implicit except block of a safecall method catches an exception leaving
  an explicit except block of the method: the explicit block's exception is
  released when the unwind leaves it }
type
  TSafeCaller = class
    SeenId: longint;
    function SafeCallException(aExceptObject: TObject; aExceptAddr: CodePointer): HResult; override;
    procedure Run; safecall;
  end;

function TSafeCaller.SafeCallException(aExceptObject: TObject; aExceptAddr: CodePointer): HResult;
begin
  SeenId := 0;
  if aExceptObject is TTracked then
    SeenId := TTracked(aExceptObject).Id;
  Check(Destroyed[1] = 1, 'safecall: the explicit block''s exception is not destroyed once it was left');
  Result := HResult($80004005);
end;

procedure TSafeCaller.Run; safecall;
begin
  try
    raise TTracked.Create(1);
  except
    on E: TTracked do
      try
        raise TTracked.Create(2);
      finally
        inc(FinallyRuns);
        Check(Destroyed[1] = 0, 'safecall: the handled exception is destroyed before the finally');
      end;
  end;
end;

procedure SafecallImplicitScope;
var
  lCaller: TSafeCaller;
begin
  Start;
  lCaller := TSafeCaller.Create;
  try
    try
      lCaller.Run;
    except
      on E: Exception do
        Check(not (E is TTracked), 'safecall: a tracked exception left the safecall method');
    end;
    Check(lCaller.SeenId = 2, 'safecall: SafeCallException saw object ' + IntToStr(lCaller.SeenId));
    Check(FinallyRuns = 1, 'safecall: the finally ran ' + IntToStr(FinallyRuns) + ' times');
  finally
    lCaller.Free;
  end;
  Done('safecall', 2);
end;

{$ifdef win64}
{ the exception an except block handles is released when another exception
  leaves the block, and its destructor raises: that exception is destroyed
  there, and the leaving one goes on (on i386-win32 the destructor's exception
  takes the place of the leaving one) }
procedure ReleasedDestructorRaises;
var
  t: TTracked;
begin
  Start;
  try
    try
      t := TTracked.Create(1);
      t.RaiseInDestroy := true;
      raise t;
    except
      on E: TTracked do
        raise TTracked.Create(3);
    end;
  except
    on E3: TTracked do
      Check(E3.Id = 3, 'released destructor: wrong exception caught');
  end;
  Done('released destructor', 3);
end;
{$endif win64}
{$endif}

procedure DestructorRaises;
var
  t: TTracked;
begin
  Start;
  try
    try
      t := TTracked.Create(1);
      t.RaiseInDestroy := true;
      raise t;
    except
      on E: TTracked do
        Check(E.Id = 1, 'destructor: wrong exception caught');
    end;
  except
    on E2: TTracked do
      Check(E2.Id = 2, 'destructor: the destructor''s exception is not caught');
  end;
  Done('destructor', 2);
end;

begin
  LeaveExceptBlock;
  LeaveBareExceptBlock;
  CaughtInsideExceptBlock;
  BareRaise;
  AcquiredException;
  ExitThroughFinally;
  BreakThroughFinally;
  ExitInsideOuterExceptBlock;
  ContinueInsideOuterExceptBlock;
  LeaveInnerCaughtInOuter;
  LeaveTwoNestedExceptBlocks;
  LeaveFromCalledRoutine;
  Recursion;
  CaughtInsideFinally;
  ThirdFromFinally;
  LocalUnwindInFinally;
  LocalUnwindThenThird;
  LocalUnwindAbandoned;
  ReplacedByCaughtInYoungerFrame;
  UnhandledReplacedByCaught;
{$ifdef USE_WIN_SEH}
  NativeUnwindStatus;
  SafecallImplicitScope;
{$ifdef win64}
  ReleasedDestructorRaises;
{$endif win64}
{$endif}
  DestructorRaises;
  if Failures = 0 then
    writeln('ok')
  else
    halt(1);
end.
