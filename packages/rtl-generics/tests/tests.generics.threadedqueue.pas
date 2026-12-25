{ Tests of TThreadedQueue<T> }
unit tests.generics.threadedqueue;

{$mode delphi}{$H+}

interface

uses
  fpcunit, testregistry, Classes, SysUtils, Types, SyncObjs, Generics.Collections;

type
  TStringQueue = TThreadedQueue<string>;
  TIntegerQueue = TThreadedQueue<Integer>;
  TNativeIntQueue = TThreadedQueue<NativeInt>;
  TInterfaceQueue = TThreadedQueue<IInterface>;

  { TTestThreadedQueue }

  TTestThreadedQueue = class(TTestCase)
  private
    procedure AssertWait(const AMessage: string; AExpected, AActual: TWaitResult);
    procedure ShutDownWaiting(APush: Boolean);
    procedure ManyThreads(ATimeout: Cardinal);
  published
    procedure TestOrder;
    procedure TestSizes;
    procedure TestTimeout;
    procedure TestGrow;
    procedure TestShutDown;
    procedure TestIntegerItems;
    procedure TestReleasesItems;
    procedure TestShutDownEndsPops;
    procedure TestShutDownEndsPushes;
    procedure TestEachWaitingPopGetsAnItem;
    procedure TestEachWaitingPushGetsAPlace;
    procedure TestFailedCopy;
    procedure TestManyThreads;
    procedure TestManyThreadsWithTimeouts;
  end;

implementation

const
  // the time out of a wait that has to end earlier: a lost wake up then fails a test and does not hang it
  cLong = 60000;

type
  { TQueueThread }

  // pushes the numbers from FFirst on, or pops as many and adds them up
  TQueueThread = class(TThread)
  private
    FQueue: TIntegerQueue;
    FPush, FRetry: Boolean;
    FFirst, FCount, FDone: Integer;
    FSum: Int64;
    FLast: TWaitResult;
  protected
    procedure Execute; override;
  public
    constructor Create(AQueue: TIntegerQueue; APush: Boolean; AFirst, ACount: Integer; ARetry: Boolean = False);
  end;

constructor TQueueThread.Create(AQueue: TIntegerQueue; APush: Boolean; AFirst, ACount: Integer; ARetry: Boolean);
begin
  FRetry := ARetry;
  FQueue := AQueue;
  FPush := APush;
  FFirst := AFirst;
  FCount := ACount;
  FLast := wrError;
  inherited Create(False);
end;

procedure TQueueThread.Execute;
var
  i, n, LItem: Integer;
begin
  for i := 0 to FCount - 1 do
  begin
    if FPush then
      repeat
        FLast := FQueue.PushItem(FFirst + i);
      until (FLast <> wrTimeout) or not FRetry
    else
    begin
      repeat
        FLast := FQueue.PopItem(n, LItem);
      until (FLast <> wrTimeout) or not FRetry;
      if FLast = wrSignaled then
        Inc(FSum, LItem);
    end;
    if FLast <> wrSignaled then
      Exit;
    Inc(FDone);
  end;
end;

// Waits until the threads are done with the queue. False: one was not woken, it went on when its time was over.
function WaitForAll(const AThreads: array of TQueueThread): Boolean;
var
  LStart: QWord;
  i: Integer;
begin
  LStart := GetTickCount64;
  for i := 0 to High(AThreads) do
    AThreads[i].WaitFor;
  Result := GetTickCount64 - LStart < cLong div 2;
end;

{ TTestThreadedQueue }

procedure TTestThreadedQueue.AssertWait(const AMessage: string; AExpected, AActual: TWaitResult);
begin
  AssertEquals(AMessage, Ord(AExpected), Ord(AActual));
end;

procedure TTestThreadedQueue.TestOrder;
var
  q: TStringQueue;
  i: Integer;
begin
  q := TStringQueue.Create(3, 0, 0);
  try
    for i := 1 to 20 do
    begin
      q.PushItem(IntToStr(i));
      q.PushItem(IntToStr(-i));
      AssertEquals(IntToStr(i), q.PopItem);
      AssertEquals(IntToStr(-i), q.PopItem);
    end;
    AssertEquals('items left', 0, q.QueueSize);
    AssertEquals('pushed', 40, q.TotalItemsPushed);
    AssertEquals('popped', 40, q.TotalItemsPopped);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestSizes;
var
  q: TStringQueue;
  n: Integer;
  nn: NativeInt;
  s: string;
begin
  q := TStringQueue.Create(2, 0, 0);
  try
    AssertWait('first push', wrSignaled, q.PushItem('a', n));
    AssertEquals('size after the first push', 1, n);
    AssertWait('second push', wrSignaled, q.PushItem('b', nn));
    AssertEquals('size after the second push', 2, nn);
    AssertWait('push into a full queue', wrTimeout, q.PushItem('c', n));
    AssertEquals('size of the full queue', 2, n);
    AssertEquals('pushed', 2, q.TotalItemsPushed);

    AssertWait('first pop', wrSignaled, q.PopItem(n, s));
    AssertEquals('first item', 'a', s);
    AssertEquals('size after the first pop', 1, n);
    AssertEquals('second item', 'b', q.PopItem(nn));
    AssertEquals('size after the second pop', 0, nn);
    s := 'x';
    AssertWait('pop from an empty queue', wrTimeout, q.PopItem(nn, s));
    AssertEquals('item from an empty queue', '', s);
    AssertEquals('size of the empty queue', 0, nn);
    AssertEquals('item as a result', '', q.PopItem(n));
    AssertEquals('popped', 2, q.TotalItemsPopped);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestTimeout;
var
  q: TStringQueue;
  s: string;
  t: QWord;
begin
  q := TStringQueue.Create(1, 100, 200);
  try
    t := GetTickCount64;
    AssertWait('pop from an empty queue', wrTimeout, q.PopItem(s));
    t := GetTickCount64 - t;
    AssertTrue('a pop waits for its time out, not for ' + IntToStr(t) + ' ms', t >= 150);
    q.PushItem('a');
    t := GetTickCount64;
    AssertWait('push into a full queue', wrTimeout, q.PushItem('b'));
    t := GetTickCount64 - t;
    AssertTrue('a push waits for its time out, not for ' + IntToStr(t) + ' ms', t >= 50);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestGrow;
var
  q: TStringQueue;
  i: Integer;
begin
  q := TStringQueue.Create(3, 0, 0);
  try
    for i := 1 to 3 do
      q.PushItem(IntToStr(i));
    q.PopItem;
    q.PopItem;
    q.PushItem('4');
    q.PushItem('5');
    // the items lie around the end of the buffer now
    q.Grow(2);
    AssertWait('first new place', wrSignaled, q.PushItem('6'));
    AssertWait('second new place', wrSignaled, q.PushItem('7'));
    AssertWait('no third one', wrTimeout, q.PushItem('8'));
    AssertEquals('3', q.PopItem);
    q.Grow(-1);
    AssertWait('the free place is gone', wrTimeout, q.PushItem('8'));
    try
      q.Grow(-1);
      Fail('a place that holds an item cannot be taken away');
    except
      on EArgumentOutOfRangeException do ;
    end;
    for i := 4 to 7 do
      AssertEquals(IntToStr(i), q.PopItem);
  finally
    q.Free;
  end;
  q := TStringQueue.Create(0, 0, 0);
  try
    AssertWait('a queue without a place', wrTimeout, q.PushItem('a'));
    q.Grow(1);
    AssertWait('a queue with one', wrSignaled, q.PushItem('a'));
    AssertEquals('a', q.PopItem);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestShutDown;
var
  q: TStringQueue;
  s: string;
  n: Integer;
begin
  q := TStringQueue.Create(2);
  try
    q.PushItem('a');
    q.PushItem('b');
    AssertFalse('before', q.ShutDown);
    q.DoShutDown;
    AssertTrue('after', q.ShutDown);
    AssertWait('push into a full queue', wrSignaled, q.PushItem('c', n));
    AssertEquals('size after it', 2, n);
    AssertWait('first pop', wrSignaled, q.PopItem(s));
    AssertEquals('first item', 'a', s);
    AssertWait('push into a free place', wrSignaled, q.PushItem('c', n));
    AssertEquals('size after it', 1, n);
    AssertEquals('second item', 'b', q.PopItem);
    s := 'x';
    AssertWait('pop from the empty queue', wrSignaled, q.PopItem(s));
    AssertEquals('item from the empty queue', '', s);
    AssertEquals('pushed', 2, q.TotalItemsPushed);
    AssertEquals('popped', 2, q.TotalItemsPopped);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestIntegerItems;
var
  q: TIntegerQueue;
  qn: TNativeIntQueue;
  n, i: Integer;
  nn: NativeInt;
begin
  q := TIntegerQueue.Create(2, 0, 0);
  try
    q.PushItem(11);
    q.PushItem(22, n);
    AssertEquals(2, n);
    AssertWait('Integer', wrSignaled, q.PopItem(n, i));
    AssertEquals(11, i);
    AssertEquals(1, n);
    AssertEquals(22, q.PopItem);
  finally
    q.Free;
  end;
  qn := TNativeIntQueue.Create(2, 0, 0);
  try
    qn.PushItem(33);
    AssertWait('NativeInt', wrSignaled, qn.PopItem(n, nn));
    AssertEquals(33, nn);
    AssertEquals(0, n);
  finally
    qn.Free;
  end;
end;

procedure TTestThreadedQueue.TestReleasesItems;
var
  q: TInterfaceQueue;
  o: TInterfacedObject;
  i: IInterface;
begin
  o := TInterfacedObject.Create;
  i := o;
  q := TInterfaceQueue.Create(2, 0, 0);
  try
    q.PushItem(i);
    AssertEquals('in the queue', 2, o.RefCount);
    q.PopItem;
    AssertEquals('popped', 1, o.RefCount);
    q.PushItem(i);
  finally
    q.Free;
  end;
  AssertEquals('freed with the queue', 1, o.RefCount);
end;

procedure TTestThreadedQueue.ShutDownWaiting(APush: Boolean);
var
  q: TIntegerQueue;
  t: array[0..3] of TQueueThread;
  i: Integer;
begin
  q := TIntegerQueue.Create(1, cLong, cLong);
  try
    if APush then
      q.PushItem(1);
    for i := 0 to High(t) do
      t[i] := TQueueThread.Create(q, APush, 2, 1);
    Sleep(100);
    q.DoShutDown;
    AssertTrue('each thread was woken', WaitForAll(t));
    for i := 0 to High(t) do
    begin
      AssertWait('thread ' + IntToStr(i), wrSignaled, t[i].FLast);
      t[i].Free;
    end;
    AssertEquals('items', Ord(APush), q.QueueSize);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestShutDownEndsPops;
begin
  ShutDownWaiting(False);
end;

procedure TTestThreadedQueue.TestShutDownEndsPushes;
begin
  ShutDownWaiting(True);
end;

procedure TTestThreadedQueue.TestEachWaitingPopGetsAnItem;
var
  q: TIntegerQueue;
  t: array[0..7] of TQueueThread;
  i: Integer;
  LSum: Int64;
begin
  q := TIntegerQueue.Create(Length(t), cLong, cLong);
  try
    for i := 0 to High(t) do
      t[i] := TQueueThread.Create(q, False, 0, 1);
    Sleep(100);
    for i := 0 to High(t) do
      q.PushItem(1 shl i);
    AssertTrue('each thread was woken', WaitForAll(t));
    LSum := 0;
    for i := 0 to High(t) do
    begin
      AssertWait('thread ' + IntToStr(i), wrSignaled, t[i].FLast);
      Inc(LSum, t[i].FSum);
      t[i].Free;
    end;
    AssertEquals('each item once', 255, LSum);
  finally
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestEachWaitingPushGetsAPlace;
var
  q: TIntegerQueue;
  t: array[0..7] of TQueueThread;
  i: Integer;
begin
  q := TIntegerQueue.Create(1, cLong, cLong);
  try
    q.PushItem(0);
    for i := 0 to High(t) do
      t[i] := TQueueThread.Create(q, True, i, 1);
    Sleep(100);
    q.Grow(Length(t));
    AssertTrue('each thread was woken', WaitForAll(t));
    for i := 0 to High(t) do
    begin
      AssertWait('thread ' + IntToStr(i), wrSignaled, t[i].FLast);
      t[i].Free;
    end;
    AssertEquals('items', 1 + Length(t), q.QueueSize);
  finally
    q.Free;
  end;
end;

type
  // the second copy of an item since Arm raises: that of the first pop
  TBrittle = record
    Value: Integer;
    class var Armed, Copies: LongInt;
    class procedure Arm; static;
    class operator Copy(constref ASource: TBrittle; var ADest: TBrittle);
  end;

  TBrittleThread = class(TThread)
  private
    FQueue: TThreadedQueue<TBrittle>;
    FItem: TBrittle;
    FRaised: Boolean;
  protected
    procedure Execute; override;
  end;

class procedure TBrittle.Arm;
begin
  Copies := 0;
  Armed := 1;
end;

class operator TBrittle.Copy(constref ASource: TBrittle; var ADest: TBrittle);
begin
  if (Armed = 1) and (InterlockedIncrement(Copies) = 2) then
    raise Exception.Create('not copied');
  ADest.Value := ASource.Value;
end;

procedure TBrittleThread.Execute;
begin
  try
    FQueue.PopItem(FItem);
  except
    FRaised := True;
  end;
end;

procedure TTestThreadedQueue.TestFailedCopy;
var
  q: TThreadedQueue<TBrittle>;
  t: array[0..1] of TBrittleThread;
  LItem: TBrittle;
  i: Integer;
  LStart: QWord;
begin
  q := TThreadedQueue<TBrittle>.Create(2, cLong, cLong);
  try
    for i := 0 to High(t) do
    begin
      t[i] := TBrittleThread.Create(True);
      t[i].FQueue := q;
      t[i].Start;
    end;
    Sleep(100);
    LItem.Value := 5;
    TBrittle.Arm;
    LStart := GetTickCount64;
    q.PushItem(LItem);
    for i := 0 to High(t) do
      t[i].WaitFor;
    AssertTrue('the other thread was woken', GetTickCount64 - LStart < cLong div 2);
    AssertTrue('one pop fails', t[0].FRaised <> t[1].FRaised);
    AssertEquals('the other one has the item', 5, t[Ord(t[0].FRaised)].FItem.Value);
    AssertEquals('items', 0, q.QueueSize);
    for i := 0 to High(t) do
      t[i].Free;
  finally
    TBrittle.Armed := 0;
    q.Free;
  end;
end;

procedure TTestThreadedQueue.TestManyThreads;
begin
  ManyThreads(cLong);
end;

procedure TTestThreadedQueue.TestManyThreadsWithTimeouts;
begin
  ManyThreads(1);
end;

procedure TTestThreadedQueue.ManyThreads(ATimeout: Cardinal);
const
  cSide = 4;
  cItems = 5000;
var
  q: TIntegerQueue;
  t: array[0..2 * cSide - 1] of TQueueThread;
  i, LDone: Integer;
  LSum: Int64;
begin
  q := TIntegerQueue.Create(3, ATimeout, ATimeout);
  try
    for i := 0 to High(t) do
      t[i] := TQueueThread.Create(q, Odd(i), 1 + (i div 2) * cItems, cItems, True);
    AssertTrue('each thread was woken', WaitForAll(t));
    LSum := 0;
    LDone := 0;
    for i := 0 to High(t) do
    begin
      AssertWait('thread ' + IntToStr(i), wrSignaled, t[i].FLast);
      Inc(LDone, t[i].FDone);
      Inc(LSum, t[i].FSum);
      t[i].Free;
    end;
    AssertEquals('pushes and pops', 2 * cSide * cItems, LDone);
    AssertEquals('sum of the items', Int64(cSide * cItems) * (cSide * cItems + 1) div 2, LSum);
    AssertEquals('items left', 0, q.QueueSize);
    AssertEquals('pushed', cSide * cItems, q.TotalItemsPushed);
    AssertEquals('popped', cSide * cItems, q.TotalItemsPopped);
  finally
    q.Free;
  end;
end;

initialization
  RegisterTest(TTestThreadedQueue);
end.
