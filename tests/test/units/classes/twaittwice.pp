{ %target=win32,win64,linux,freebsd,darwin,android }
{ TThread.WaitFor on a thread that was waited for before }
program twaittwice;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cthreads, BaseUnix,
{$endif}
  Classes;

type
  TRetThread = class(TThread)
  private
    FDelay, FResult: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(aDelay, aResult: Integer);
  end;

  TWaiter = class(TThread)
  private
    FTarget: TThread;
  protected
    procedure Execute; override;
  public
    constructor Create(aTarget: TThread);
  end;

  { ends after THelper.WaitForTarget has started }
  THeldThread = class(TThread)
  protected
    procedure Execute; override;
  end;

{$ifdef unix}
  { waits for itself, which fails, and goes on }
  TSelfWaiter = class(TThread)
  private
    FWaited: Boolean;
    FWaitResult: Integer;
  protected
    procedure Execute; override;
  end;
{$endif unix}

  THelper = class
    Target: TThread;
    WaitResult: Integer;
    procedure WaitForTarget;
  end;

var
  Failures: Integer = 0;
  HelperStarted: Boolean = False;


{$ifdef unix}
{ ends the program if a wait never returns }
function Watchdog(aParam: Pointer): PtrInt;

begin
  Result:=0;
  TThread.Sleep(30000);
  FpExit(10);
end;
{$endif unix}


constructor TRetThread.Create(aDelay, aResult: Integer);

begin
  FDelay:=aDelay;
  FResult:=aResult;
  inherited Create(False);
end;


procedure TRetThread.Execute;

begin
  Sleep(FDelay);
  ReturnValue:=FResult;
end;


constructor TWaiter.Create(aTarget: TThread);

begin
  FTarget:=aTarget;
  inherited Create(False);
end;


procedure TWaiter.Execute;

begin
  ReturnValue:=FTarget.WaitFor;
end;


procedure THeldThread.Execute;

begin
  while not HelperStarted do
    Sleep(10);
  Sleep(50);
  ReturnValue:=42;
end;


{$ifdef unix}
procedure TSelfWaiter.Execute;

begin
  FWaitResult:=WaitFor;
  FWaited:=True;
  Sleep(200);
  ReturnValue:=42;
end;
{$endif unix}


procedure THelper.WaitForTarget;

begin
  HelperStarted:=True;
  WaitResult:=Target.WaitFor;
end;


procedure Check(const aName: string; aValue, aExpected: Integer);

begin
  if aValue=aExpected then
    exit;
  writeln(aName,': ',aValue,', expected ',aExpected);
  Inc(Failures);
end;


var
  lFirst, lSecond: TRetThread;
  lWaiter: TWaiter;
  lHeld: THeldThread;
  lHelper: THelper;
{$ifdef unix}
  lSelf: TSelfWaiter;
  lId: TThreadID;
{$endif unix}

begin
{$ifdef unix}
  BeginThread(@Watchdog,nil,lId);
{$endif unix}

  { the main thread waits twice }
  lFirst:=TRetThread.Create(20,42);
  Check('first wait',lFirst.WaitFor,42);
  Check('second wait',lFirst.WaitFor,42);
  lFirst.Free;

  { a thread that starts after the first wait can get the same handle }
  lFirst:=TRetThread.Create(20,42);
  Check('wait before the other thread',lFirst.WaitFor,42);
  lSecond:=TRetThread.Create(300,43);
  Check('second wait beside another thread',lFirst.WaitFor,42);
  Check('the other thread',lSecond.WaitFor,43);
  lFirst.Free;
  lSecond.Free;

  { the newer thread, which can have the same handle and ID, waits for the first one }
  lFirst:=TRetThread.Create(20,42);
  Check('wait before the newer thread',lFirst.WaitFor,42);
  lWaiter:=TWaiter.Create(lFirst);
  Check('second wait in a newer thread',lWaiter.WaitFor,42);
  lWaiter.Free;
  lFirst.Free;

  { another thread waits first }
  lFirst:=TRetThread.Create(20,42);
  lWaiter:=TWaiter.Create(lFirst);
  Check('wait in another thread',lWaiter.WaitFor,42);
  Check('wait after another thread',lFirst.WaitFor,42);
  lWaiter.Free;
  lFirst.Free;

  { while the main thread waits, it calls a method that waits for the same thread }
  lHelper:=THelper.Create;
  lHeld:=THeldThread.Create(False);
  lHelper.Target:=lHeld;
  TThread.ForceQueue(nil,@lHelper.WaitForTarget);
  Check('wait around another wait',lHeld.WaitFor,42);
  Check('wait inside another wait',lHelper.WaitResult,42);
  lHeld.Free;
  lHelper.Free;

{$ifdef unix}
  lSelf:=TSelfWaiter.Create(False);
  while not lSelf.FWaited do
    TThread.Sleep(10);
  { not the main thread, which waits until Finished is set }
  lWaiter:=TWaiter.Create(lSelf);
  Check('wait for a thread that waited for itself',lWaiter.WaitFor,42);
  Check('wait of a thread for itself',lSelf.FWaitResult,-1);
  lWaiter.Free;
  lSelf.Free;
{$endif unix}

  if Failures<>0 then
    halt(1);
  writeln('ok');
end.
