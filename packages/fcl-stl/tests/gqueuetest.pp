{$mode objfpc}

unit gqueuetest;

interface

uses fpcunit, testregistry, gqueue;

type TQueuelli=specialize TQueue<longint>;

type TGTQueueTest = class(TTestCase)
  Published
    procedure TQueueTest;
    // Grow the queue while its head moves forward (issue #38306)
    procedure TestGrowWhilePopping;
  public
    procedure Setup;override;
    procedure TearDown;override;
  private
    data:TQueuelli;
  end;

implementation

procedure TGTQueueTest.TQueueTest;
var i:longint;
begin
  AssertEquals('Not IsEmpty', true, data.IsEmpty);
  for i:=0 to 10 do
    data.push(i);
  for i:=0 to 10 do begin
    AssertEquals('Wrong data', i, data.front);
    AssertEquals('Wrong size', 11-i, SizeInt(data.size));
    data.pop;
  end;
  AssertEquals('Not IsEmpty', true, data.IsEmpty);
end;

procedure TGTQueueTest.TestGrowWhilePopping;

var
  i, lNext, lExpected: longint;
  lOrderOk: Boolean;

begin
  lNext:=0;
  for i:=0 to 1000000 do
    begin
    data.Push(lNext);
    Inc(lNext);
    data.Push(lNext);
    Inc(lNext);
    data.Pop;
    end;
  AssertEquals('Size after pushing two and popping one', 1000001, SizeInt(data.Size));
  lExpected:=1000001;
  lOrderOk:=True;
  while lOrderOk and not data.IsEmpty do
    begin
    lOrderOk:=data.Front=lExpected;
    Inc(lExpected);
    data.Pop;
    end;
  AssertTrue('Remaining elements in push order', lOrderOk);
  AssertEquals('Elements popped', lNext, lExpected);
end;

procedure TGTQueueTest.Setup;
begin
  data:=TQueuelli.create;
end;

procedure TGTQueueTest.TearDown;
begin
  data.Free;
end;

initialization
  RegisterTest(TGTQueueTest);
end.
