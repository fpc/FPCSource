unit tcpunit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, tspunit, tstypes, tsstring;

type

  { TTestPUnitLog }

  TTestPUnitLog = class(TTestCase)
  private
    FLog : TPUnitLog;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    // Add records to the log, | is the field separator
    procedure AddRecords(const aRecords : array of string);
    // Check name, status and log of a result
    procedure AssertResult(aIndex : Integer; const aName : string; aStatus : TTestStatus; const aLog : string);
  published
    procedure TestResults;
    procedure TestEscapes;
    procedure TestUnfinishedOutput;
    procedure TestAbort;
    procedure TestNoResult;
    procedure TestSuiteFailure;
    procedure TestNoRecords;
    procedure TestLongLog;
    procedure TestProgramName;
  end;

implementation

procedure TTestPUnitLog.SetUp;

begin
  inherited SetUp;
  FLog:=TPUnitLog.Create;
end;


procedure TTestPUnitLog.TearDown;

begin
  FreeAndNil(FLog);
  inherited TearDown;
end;


procedure TTestPUnitLog.AddRecords(const aRecords : array of string);

var
  lRecord : string;

begin
  for lRecord in aRecords do
    FLog.AddLine('#punit'#9+StringReplace(lRecord,'|',#9,[rfReplaceAll]));
end;


procedure TTestPUnitLog.AssertResult(aIndex : Integer; const aName : string; aStatus : TTestStatus; const aLog : string);

begin
  AssertEquals('Name',aName,FLog[aIndex].Name);
  AssertEquals('Status of '+aName,StatusText[aStatus],StatusText[FLog[aIndex].Status]);
  AssertEquals('Log of '+aName,aLog,FLog[aIndex].Log);
end;


procedure TTestPUnitLog.TestResults;

begin
  AddRecords(['run|5','inactive|S/Off','start|S/Ok','ok|S/Ok|12','start|S/Bad','fail|S/Bad|0|Wrong',
              'start|S/Err','error|S/Err|0|Broken','start|S/Ign','ignored|S/Ign|0|Not here',
              'start|S/Empty','empty|S/Empty|0','end|5|2|1|0']);
  AssertTrue('Records',FLog.HasRecords);
  AssertEquals('Count',6,FLog.Count);
  AssertResult(0,'S/Off',stskippingRunTest,'Inactive');
  AssertResult(1,'S/Ok',stSuccessFullyRun,'');
  AssertResult(2,'S/Bad',stFailedToRun,'Wrong');
  AssertResult(3,'S/Err',stFailedToRun,'Broken');
  AssertResult(4,'S/Ign',stskippingRunTest,'Not here');
  AssertResult(5,'S/Empty',stskippingRunTest,'Not implemented');
  AssertEquals('Not run',0,FLog.NotRun);
  AssertEquals('Failures','S/Bad: Wrong'+LineEnding+'S/Err: Broken'+LineEnding,FLog.GetFailures);
end;


procedure TTestPUnitLog.TestEscapes;

begin
  AddRecords(['run|1','start|S/a\tb','fail|S/a\tb|0|c:\\new\r\nline']);
  AssertEquals('Count',1,FLog.Count);
  AssertResult(0,'S/a'#9'b',stFailedToRun,'c:\new'#13#10'line');
end;


procedure TTestPUnitLog.TestUnfinishedOutput;

begin
  AddRecords(['run|1','start|S/Ok']);
  FLog.AddLine('complete line');
  FLog.AddLine('unfinished#punit'#9'ok'#9'S/Ok'#9'0');
  AssertEquals('Count',1,FLog.Count);
  AssertResult(0,'S/Ok',stSuccessFullyRun,'');
  AssertEquals('Other output','complete line'+LineEnding+'unfinished'+LineEnding,FLog.GetFailures);
end;


procedure TTestPUnitLog.TestAbort;

begin
  AddRecords(['run|3','start|S/Ok','ok|S/Ok|0','start|S/Halt','abort|S/Halt|5']);
  AssertEquals('Count',2,FLog.Count);
  AssertResult(1,'S/Halt',stFailedToRun,'Program stopped in this test, exit code 5');
  AssertEquals('Not run',1,FLog.NotRun);
  AssertTrue('Not run in failures',Pos('Tests that were not run: 1',FLog.GetFailures)>0);
end;


procedure TTestPUnitLog.TestNoResult;

begin
  AddRecords(['run|1','start|S/Killed']);
  AssertEquals('Count',1,FLog.Count);
  AssertResult(0,'S/Killed',stFailedToRun,'Test did not finish');
end;


procedure TTestPUnitLog.TestSuiteFailure;

begin
  AddRecords(['run|2','setupfail|S|no file','start|T/Ok','ok|T/Ok|0','teardownfail|T|no disk','end|1|0|0|2']);
  AssertEquals('Count',1,FLog.Count);
  AssertEquals('Failures','Setup of suite S failed: no file'+LineEnding+'Teardown of suite T failed: no disk'+LineEnding+
               'Tests that were not run: 1'+LineEnding,FLog.GetFailures);
end;


procedure TTestPUnitLog.TestNoRecords;

begin
  FLog.AddLine('Output');
  AssertFalse('Records',FLog.HasRecords);
  AssertEquals('Count',0,FLog.Count);
end;


procedure TTestPUnitLog.TestLongLog;

var
  lLines : TStringList;
  lLogs : TPUnitLogs;

begin
  lLogs:=nil;
  lLines:=TStringList.Create;
  try
    lLines.Add(line_separation);
    lLines.Add(failed_to_compile+'c.pp 2026/12/30 10:00:00');
    lLines.Add('c.pp(1,1) Fatal: error');
    lLines.Add(line_separation);
    lLines.Add(successfully_run+'../rtl/tests/a.pp 2026/12/30 10:00:00');
    lLines.Add('#punit'#9'start'#9'S/A');
    lLines.Add('#punit'#9'ok'#9'S/A'#9'0');
    lLines.Add(line_separation);
    lLines.Add(known_problem+'some note');
    lLines.Add(failed_to_run+'b.pp 2026/12/30 10:00:00 (1)');
    lLines.Add('#punit'#9'start'#9'S/B');
    lLines.Add('text'+line_separation);
    lLines.Add(failed_to_run+'d.pp 2026/12/30 10:00:00 (1)');
    lLines.Add('no records');
    lLogs:=TPUnitLogs.Create;
    lLogs.Load(lLines);
    AssertNull('Not run',lLogs.Find('c.pp'));
    AssertNull('No records',lLogs.Find('d.pp'));
    AssertNotNull('Successful program',lLogs.Find('../rtl/tests/a.pp'));
    AssertEquals('Successful test','S/A',lLogs.Find('../rtl/tests/a.pp')[0].Name);
    AssertNotNull('Failed program',lLogs.Find('b.pp'));
    AssertEquals('Failed test','S/B',lLogs.Find('b.pp')[0].Name);
    AssertTrue('Output before the separator',Pos('text'+LineEnding,lLogs.Find('b.pp').GetFailures)>0);
  finally
    lLogs.Free;
    lLines.Free;
  end;
end;


procedure TTestPUnitLog.TestProgramName;

begin
  AssertEquals('Test','../rtl/tests/a.pp',PUnitProgramName('../rtl/tests/a.pp/S/A'));
  AssertEquals('Program','webtbs/tw1.pp',PUnitProgramName('webtbs/tw1.pp'));
end;


begin
  RegisterTest(TTestPUnitLog);
end.
