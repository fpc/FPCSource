unit utcmonitor;

{$mode ObjFPC}
{$modeswitch advancedrecords}

{
  This unit only tests the monitor hook functionality, it does not test actual locking or signaling mechanisms.
}



interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, punit;
{$ENDIF FPC_DOTTEDUNITS}

Type
  TTestObject = Class(TObject)
  end;


implementation

Type
  TMonitorCallStat = Record
    CallCount : Integer;
    LastObject : TObject;
  end;

  TMonitorCall = (mcEnter,mcExit,mcPulse,mcPulseAll,mcEnterTimeout,mcTryEnter,mcWait,mcSetDefaultSpinCount, mcGetDefaultSpinCount, mcWaitLock,mcFreeData);

  TMonitorCallStatsArray = Array[TMonitorCall] of TMonitorCallStat;

  TCallStats = record
    Stats : TMonitorCallStatsArray;
    Procedure Clear;
  end;


var
  _Orig, _OldMonitor, _Monitor : TMonitorManager;
  _stats : TCallStats;
  aLastTimeout,DefSpinCount : Longint;
  Obj1,Obj2 : TTestObject;
  aLastLock : TObject;
  aLastFreeData : Pointer;

Procedure TstStat(aCall : TMonitorCall; aObject : TObject);

begin
  aLastTimeout:=0;
  aLastLock:=Nil;
  inc(_stats.Stats[aCall].CallCount);
  _stats.Stats[aCall].LastObject:=aObject;
end;

procedure TstEnter(const aObject : TObject);

begin
  tstStat(mcEnter,aObject);
end;

procedure TstLeave(const aObject : TObject);

begin
  tstStat(mcExit,aObject);
end;

procedure TstPulse(const aObject : TObject);

begin
  tstStat(mcPulse,aObject);
end;

procedure TstPulseAll(const aObject : TObject);

begin
  tstStat(mcPulseAll,aObject);
end;


function tstTryEnter(const aObject : TObject) : Boolean;

begin
  Result:=True;
  tstStat(mcTryEnter,aObject);
end;

function tstEnterTimeout(const aObject : TObject; aTimeout : Cardinal) : Boolean;

begin
  Result:=False;
  tstStat(mcEnterTimeout,aObject);
  aLastTimeout:=aTimeout;
end;

function tstWaitTimeout(const aObject : TObject; aTimeout : Cardinal) : Boolean;

begin
  Result:=False;
  tstStat(mcWait,aObject);
  aLastTimeout:=aTimeout;
end;

function tstGetDefaultSpinCount : Longint;
begin
  Result:=DefSpinCount;
  tstStat(mcGetDefaultSpinCount,Nil);
end;

procedure tstSetDefaultSpinCount(const aValue : Longint);
begin
  tstStat(mcSetDefaultSpinCount,Nil);
  DefSpinCount:=aValue;
end;

function tstDowaitLock(const aObject,aLock : TObject; aTimeout : Cardinal) : Boolean;

begin
  Result:=False;
  tstStat(mcWaitLock,aObject);
  aLastLock:=aLock;
  aLastTimeout:=aTimeout;
end;

procedure TstFreeMonitorData(aData: Pointer);
begin
  tstStat(mcFreeData,Nil);
  aLastFreeData:=aData;
end;

Procedure InitMonitor;

begin
  _Monitor.DoEnter:=@tstEnter;
  _Monitor.DoExit:=@tstLeave;
  _Monitor.DoPulse:=@tstPulse;
  _Monitor.DoPulseAll:=@tstPulseAll;
  _Monitor.DoEnterTimeout:=@tstEnterTimeout;
  _Monitor.DoTryEnter:=@tstTryEnter;
  _Monitor.DoWait:=@tstWaitTimeout;
  _Monitor.DoSetDefaultSpinCount:=@tstSetDefaultSpinCount;
  _Monitor.DoGetDefaultSpinCount:=@tstGetDefaultSpinCount;
  _Monitor.DoWaitLock:=@tstDowaitLock;
  _Monitor.DoFreeMonitorData:=@TstFreeMonitorData;
  _OldMonitor:=SetMonitorManager(_Monitor);
end;

// every test must call this, to reset the timeout/lock
Procedure TstStart;

begin
  InitMonitor;
  _Stats.Clear;
  aLastLock:=Nil;
  aLastTimeout:=0;
end;


function DoTestSetMonitor: TTestString;

var
  m : TMonitorManager;

begin
  Result:='';
  _OldMonitor:=SetMonitorManager(_monitor);
  m:=GetMonitorManager;
  AssertEquals('Correct monitor set',m.DoEnter,_monitor.DoEnter);
  AssertNotNull('Call sets DoSetMonitorObjectData',M.DoSetMonitorObjectData);
  AssertNotNull('Call sets DoGetMonitorObjectData',M.DoGetMonitorObjectData);
end;

Function SuiteSetup : TTestString;
begin
  _Orig:=GetMonitorManager;
  Obj1:=TTestObject.Create;
  Obj2:=TTestObject.Create;
  Result:='';
end;

function SuiteTearDown : TTestString;

begin
  Result:='';
  SetMonitorManager(_Orig);
  FreeAndNil(Obj1);
  FreeAndNil(Obj2);
end;

// Returns true on error
function AssertCall(Msg : String; aCall : TMonitorCall; aCount : Integer; aLastObj : TObject; aCheckOthersZero: Boolean = True) : Boolean;

var
  C : TMonitorCall;
  S : String;

begin
  S:='';
  WriteStr(S,aCall);
  Result:=AssertEquals(Msg+': Count ('+S+')',aCount,_stats.Stats[aCall].Callcount);
  if not result then exit;
  Result:=AssertSame(Msg+': Last object ('+S+')',aLastObj,_stats.Stats[aCall].LastObject);
  if not result then exit;
  if aCheckOthersZero then
    For C in TMonitorCall do
      if C<>aCall then
        begin
        WriteStr(S,C);
        Result:=AssertEquals(Msg+': ('+S+') Count',0,_stats.Stats[C].CallCount);
        if not Result then exit;
        Result:=AssertNull(Msg+': ('+S+') last null' ,_stats.Stats[C].LastObject);
        if not Result then exit;
        end;
end;

function TestEnter : TTestString;

begin
  Result:='';
  InitMonitor;
  _stats.Clear;
  TMonitor.Enter(Obj1);
  AssertCall('Enter',mcEnter,1,Obj1,True);
  TMonitor.Enter(Obj2);
  AssertCall('Enter',mcEnter,2,Obj2,True);
end;

function TestMonitorEnter : TTestString;

begin
  Result:='';
  TstStart;
  MonitorEnter(Obj1);
  AssertCall('MonitorEnter',mcEnter,1,Obj1,True);
end;

function TestTryEnter : TTestString;

begin
  Result:='';
  TstStart;
  AssertTrue('TryEnter Result', TMonitor.TryEnter(Obj1));
  AssertCall('TryEnter',mcTryEnter,1,Obj1,True);
  TMonitor.TryEnter(Obj2);
  AssertCall('TryEnter',mcTryEnter,2,Obj2,True);
end;

function TestMonitorTryEnter : TTestString;

begin
  Result:='';
  TstStart;
  AssertTrue('MonitorTryEnter Result',MonitorTryEnter(Obj1));
  AssertCall('MonitorTryEnter',mcTryEnter,1,Obj1,True);
end;

function TestEnterTimeout : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.Enter(Obj1,120);
  AssertCall('Enter',mcEnterTimeout,1,Obj1,True);
  AssertEquals('Timeout',120,aLastTimeout);
  TMonitor.Enter(Obj2,130);
  AssertCall('Enter',mcEnterTimeout,2,Obj2,True);
  AssertEquals('Timeout',130,aLastTimeout);
end;

function TestMonitorEnterTimeout : TTestString;

begin
  Result:='';
  TstStart;
  MonitorEnter(Obj1,123);
  AssertCall('MonitorEnter',mcEnterTimeout,1,Obj1,True);
  AssertEquals('Timeout',123,aLastTimeout);
end;



function TestExit : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.Exit(Obj1);
  AssertCall('Exit',mcExit,1,Obj1,True);
end;

function TestMonitorExit : TTestString;

begin
  Result:='';
  TstStart;
  MonitorExit(Obj1);
  AssertCall('MonitorExit',mcExit,1,Obj1,True);
end;


function TestPulse : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.Pulse(Obj1);
  AssertCall('Pulse',mcPulse,1,Obj1,True);
end;

function TestMonitorPulse : TTestString;

begin
  Result:='';
  TstStart;
  MonitorPulse(Obj1);
  AssertCall('MonitorPulse',mcPulse,1,Obj1,True);
end;

function TestPulseAll : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.PulseAll(Obj1);
  AssertCall('PulseAll',mcPulseAll,1,Obj1,True);
end;

function TestMonitorPulseAll : TTestString;

begin
  Result:='';
  TstStart;
  MonitorPulseAll(Obj1);
  AssertCall('MonitorPulseAll',mcPulseAll,1,Obj1,True);
end;


function TestWait : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.Wait(Obj1,120);
  AssertCall('Wait',mcWait,1,Obj1,True);
  AssertEquals('Wait Timeout',120,aLastTimeout);
  AssertNull('Wait Lock',aLastLock);
  TMonitor.Wait(Obj2,130);
  AssertCall('Wait 2',mcWait,2,Obj2,True);
  AssertEquals('Wait 2 Timeout',130,aLastTimeout);
  AssertNull('Wait Lock',aLastLock);
end;

function TestMonitorWait : TTestString;

begin
  Result:='';
  TstStart;
  MonitorWait(Obj1,123);
  AssertCall('MonitorWait',mcWait,1,Obj1,True);
  AssertEquals('Timeout',123,aLastTimeout);
  AssertNull('Wait Lock',aLastLock);
end;

function TestWaitLock : TTestString;

begin
  Result:='';
  TstStart;
  TMonitor.Wait(Obj1,Obj2,120);
  AssertCall('Wait',mcWaitLock,1,Obj1,True);
  AssertEquals('Wait Timeout',120,aLastTimeout);
  AssertSame('Wait Lock',Obj2,aLastLock);
  TMonitor.Wait(Obj2,Obj2,130);
  AssertCall('Wait 2',mcWaitLock,2,Obj2,True);
  AssertEquals('Wait 2 Timeout',130,aLastTimeout);
  AssertSame('Wait Lock',Obj2,aLastLock);
end;

function TestMonitorWaitLock : TTestString;

begin
  Result:='';
  TstStart;
  MonitorWait(Obj1,Obj2,123);
  AssertCall('WaitLock',mcWaitLock,1,Obj1,True);
  AssertEquals('Timeout',123,aLastTimeout);
  AssertSame('Wait Lock',Obj2,aLastLock);
end;

function TestGetDefaultSpinCount : TTestString;

begin
  Result:='';
  TstStart;
  DefSpinCount:=12;
  AssertEquals('DefaultSpinCount result',12,TMonitor.DefaultSpinCount);
  AssertCall('GetDefaultSpinCount',mcGetDefaultSpinCount,1,Nil,True);
  AssertEquals('Timeout',0,aLastTimeout);
  AssertNull('Wait Lock',aLastLock);
end;

function TestSetDefaultSpinCount : TTestString;

begin
  Result:='';
  TstStart;
  DefSpinCount:=0;
  TMonitor.DefaultSpinCount:=14;
  AssertEquals('DefaultSpinCount result',14,DefSpinCount);
  AssertCall('SetDefaultSpinCount',mcSetDefaultSpinCount,1,Nil,True);
  AssertEquals('Timeout',0,aLastTimeout);
  AssertNull('Wait Lock',aLastLock);
end;

function TestGetSetObjectData : TTestString;
begin
  Result:='';
  TstStart;
  DefSpinCount:=0;
  AssertNull('Default get',_Monitor.DoGetMonitorObjectData(Obj1));
  _Monitor.DoSetMonitorObjectData(Obj1,Obj2,Nil);
  AssertEquals('After set',Obj2,_Monitor.DoGetMonitorObjectData(Obj1));
end;

function TestFreeObject : TTestString;

begin
  Result:='';
  TstStart;
  // Set the data.
  _Monitor.DoSetMonitorObjectData(Obj1,Obj2,Nil);
  FreeAndNil(Obj1);
  AssertCall('FreeData',mcFreeData,1,Nil,True);
  AssertEquals('Correct data passed',Pointer(Obj2),aLastFreeData);
end;

procedure RegisterTests;

var
  P : Psuite;

  Procedure Register(const aName : string; aTest : TTestRun);
  var
    pt : PTest;
  begin
    Pt:=AddTest(aName,aTest,P);
  end;

begin
  P:=AddSuite('Monitor',@SuiteSetup,@SuiteTearDown,Nil);
  Register('TestSetMonitor',@DoTestSetMonitor);
  Register('TestEnter',@TestEnter);
  Register('TestMonitorEnter',@TestMonitorEnter);
  Register('TestTryEnter',@TestTryEnter);
  Register('TestMonitorTryEnter',@TestMonitorTryEnter);
  Register('TestEnterTimeOut',@TestEnterTimeout);
  Register('TestMonitorEnterTimeOut',@TestMonitorEnterTimeOut);
  Register('TestExit',@TestExit);
  Register('TestMonitorExit',@TestMonitorExit);
  Register('TestPulse',@TestPulse);
  Register('TestMonitorPulse',@TestMonitorPulse);
  Register('TestPulseAll',@TestPulseAll);
  Register('TestMonitorPulseAll',@TestMonitorPulseAll);
  Register('TestWait',@TestWait);
  Register('TestMonitorWait',@TestMonitorWait);
  Register('TestWaitLock',@TestWaitLock);
  Register('TestMonitorWaitLock',@TestMonitorWaitLock);
  Register('TestGetDefaultSpinCount',@TestGetDefaultSpinCount);
  Register('TestSetDefaultSpinCount',@TestSetDefaultSpinCount);
  Register('TestGetObjectData',@TestGetSetObjectData);
  Register('TestFreeObject',@TestFreeObject);
end;

{ TCallStats }

procedure TCallStats.Clear;
begin
  Stats:=Default(TMonitorCallStatsArray);
end;

initialization
  RegisterTests;
end.
