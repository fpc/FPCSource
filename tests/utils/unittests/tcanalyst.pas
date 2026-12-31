unit tcanalyst;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, sqldb, digestanalyst, pqconnection, tcsetup, tctestsql, tsutils, tsdb, tstypes, tsstring;

type

  { TTestAnalyst }

  TTestAnalyst = class(TTestBaseSQLCase)
  private
    FAnalyst: TDBDigestAnalyzer;
    FSQL: TTestSQL;
  protected
    function GetSQL: TTestSQL; override;
    // Analyse a run of one punit program with 3 tests, of which 1 fails if aFailed is True
    procedure AnalyseRun(aFailed, aPUnit: Boolean; aDate: TDateTime);
    // Analyse a run with the given lines in the log
    procedure AnalyseLog(const aLines: array of String; aDate: TDateTime);
    // Add the platform of the analysed runs
    procedure AddPlatformData;
    // Number of test results with the given status for a test
    function CountResults(const aTest: String; aStatus: TTestStatus): Int64;
  public
    Procedure SetUp; override;
    Procedure TearDown; override;
    Property Analyst : TDBDigestAnalyzer read FAnalyst;

  Published
    Procedure TestHookup;
    procedure TestSaveResultsIdentical;
    procedure TestSaveResultsDifferSameDate;
    procedure TestSaveResultsDifferOlderDate;
    procedure TestSaveResultsDifferNewerDate;
    procedure TestPUnitResults;
    procedure TestPUnitDisabled;
    procedure TestRenamed;
    procedure TestRenamedSameTest;
  end;

implementation

{ TTestAnalyst }

function TTestAnalyst.GetSQL: TTestSQL;
begin
  Result:=FSQL;
end;

procedure TTestAnalyst.SetUp;
begin
  inherited SetUp;
  if not Assigned(TDBHelper.SQL) then
    TDBHelper.Setup;
  FSQL:=TDBHelper.SQL;
  FAnalyst:=TDBDigestAnalyzer.Create(FSQL,'');
  TDBHelper.ClearAllTables;
end;

procedure TTestAnalyst.TearDown;
begin
  FreeAndNil(FAnalyst);
  FSQL:=Nil;
  inherited TearDown;
end;

procedure TTestAnalyst.TestHookup;
begin
  AssertNotNull('SQL',SQL);
  AssertNotNull('Analyst',Analyst);
  AssertSame('Analyst SQL',SQL,Analyst.DB);
end;

procedure TTestAnalyst.TestSaveResultsDifferSameDate;
var
  lData : TTestRunData;
  lResults2,lResults : TTestResultData;
  lResultID : Int64;

begin
  lResultID:=CreateResultData(lData,lResults,1);
  SQL.AddLastResult(lResults.TestID,lData.PlatformID,lResultID);
  AssertEquals('count TESTRESULTS before',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  AssertTrue('Have iD',lResultID>0);
  lResults.ID:=0;
  lResults.TestResult:=TTestStatus.stFailedToRun;
  AssertFalse('No new record for identical date',Analyst.SaveTestResult(lResults));
  AssertEquals('count TESTRESULTS after identical date ',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  lResults2:=SQL.GetLastTestResult(lResults.TestID,lData.PlatformID);
  AssertTrue('Existing record was updated',lResults2.TestResult=lResults.TestResult);
end;

procedure TTestAnalyst.TestSaveResultsDifferOlderDate;
var
  lData : TTestRunData;
  lResults2,lResults : TTestResultData;
  lResultID : Int64;

begin
  lResultID:=CreateResultData(lData,lResults,1);
  SQL.AddLastResult(lResults.TestID,lData.PlatformID,lResultID);
  AssertEquals('count TESTRESULTS before',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  AssertTrue('Have iD',lResultID>0);
  // Simulate new run, but on older date
  lData.Date:=Date-2;
  lData.RunID:=SQL.AddRun(lData);
  // test result
  lResults.ID:=0;
  lResults.RunID:=lData.RunID;
  lResults.TestResult:=TTestStatus.stFailedToRun;
  lResults.Date:=Date-2;
  AssertFalse('No new record for identical date',Analyst.SaveTestResult(lResults));
  AssertEquals('count TESTRESULTS after identical date ',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  lResults2:=SQL.GetLastTestResult(lResults.TestID,lData.PlatformID);
  AssertTrue('Existing record was not updated',lResults2.TestResult<>lResults.TestResult);
end;

procedure TTestAnalyst.TestSaveResultsDifferNewerDate;


var
  lData : TTestRunData;
  lResults2,lResults : TTestResultData;
  lResultID : Int64;

begin
  lResultID:=CreateResultData(lData,lResults,1);
  SQL.AddLastResult(lResults.TestID,lData.PlatformID,lResultID);
  AssertEquals('count TESTRESULTS before',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  AssertTrue('Have iD',lResultID>0);
  // Simulate new run
  lData.Date:=Date;
  lData.RunID:=SQL.AddRun(lData);
  // test result
  lResults.ID:=0;
  lResults.RunID:=lData.RunID;
  lResults.TestResult:=TTestStatus.stFailedToRun;
  lResults.Date:=Date;
  AssertTrue('new record for identical date',Analyst.SaveTestResult(lResults));
  AssertEquals('count TESTRESULTS after ',2,TDBHelper.CountRecords('TESTRESULTS'));
  // these remain the same, the platform/test is the same...
  AssertEquals('count TESTLASTRESULTS after',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS after',1,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  lResults2:=SQL.GetLastTestResult(lResults.TestID,lData.PlatformID);
  AssertEquals('Existing record was updated (id)',lResults.ID,lResults2.ID);
  AssertTrue('New record was marked as last (status)',lResults2.TestResult=lResults.TestResult);
end;


procedure TTestAnalyst.TestSaveResultsIdentical;

var
  lData : TTestRunData;
  lResults : TTestResultData;
  lResultID : Int64;

begin
  lResultID:=CreateResultData(lData,lResults,1);
  SQL.AddLastResult(lResults.TestID,lData.PlatformID,lResultID);
  AssertEquals('count TESTRESULTS before',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
  AssertTrue('Have iD',lResultID>0);
  lResults.ID:=0;
  AssertFalse('No new record for identical',Analyst.SaveTestResult(lResults));
  AssertEquals('count TESTRESULTS after identical',1,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('count TESTLASTRESULTS before',1,TDBHelper.CountRecords('TESTLASTRESULTS'));
  AssertEquals('count TESTPREVIOUSRESULTS before',0,TDBHelper.CountRecords('TESTPREVIOUSRESULTS'));
end;

procedure TTestAnalyst.AnalyseRun(aFailed, aPUnit: Boolean; aDate: TDateTime);

const
  RunStatus : Array[Boolean] of String = (successfully_run,failed_to_run);

var
  lConfig : TDigestConfig;
  lData : TTestRunData;
  lLog,lLongLog : TStringList;
  lAnalyst : TDBDigestAnalyzer;

begin
  lConfig:=Default(TDigestConfig);
  lConfig.punit:=aPUnit;
  lData:=Default(TTestRunData);
  lData.OS:='linux';
  lData.CPU:='x86_64';
  lData.Version:='3.3.1';
  lData.Date:=aDate;
  lData.logfile:=GetTempFileName;
  lData.longlogfile:=GetTempFileName;
  lAnalyst:=Nil;
  lLongLog:=Nil;
  lLog:=TStringList.Create;
  try
    lLongLog:=TStringList.Create;
    lLog.Add(successfully_compiled+'p.pp');
    lLog.Add(RunStatus[aFailed]+'p.pp');
    lLongLog.Add(line_separation);
    lLongLog.Add(RunStatus[aFailed]+'p.pp');
    lLongLog.Add('#punit'#9'run'#9'2');
    lLongLog.Add('#punit'#9'inactive'#9'S/Off');
    lLongLog.Add('#punit'#9'start'#9'S/It''s');
    lLongLog.Add('#punit'#9'ok'#9'S/It''s'#9'0');
    lLongLog.Add('#punit'#9'start'#9'S/B');
    if aFailed then
      lLongLog.Add('#punit'#9'fail'#9'S/B'#9'0'#9'Not ''equal''')
    else
      lLongLog.Add('#punit'#9'ok'#9'S/B'#9'0');
    lLog.SaveToFile(lData.logfile);
    lLongLog.SaveToFile(lData.longlogfile);
    lAnalyst:=TDBDigestAnalyzer.Create(SQL,'');
    lAnalyst.Analyse(lConfig,lData);
  finally
    lAnalyst.Free;
    lLongLog.Free;
    lLog.Free;
    DeleteFile(lData.logfile);
    DeleteFile(lData.longlogfile);
  end;
end;


function TTestAnalyst.CountResults(const aTest: String; aStatus: TTestStatus): Int64;

begin
  Result:=TDBHelper.CountRecords('TESTRESULTS inner join TESTS on (TR_TEST_FK=T_ID)',
                                 Format('(T_NAME=''%s'') and (TR_RESULT=%d)',[TTestSQL.EscapeSQL(aTest),Ord(aStatus)]));
end;


procedure TTestAnalyst.AddPlatformData;

begin
  SQL.AddOS('linux');
  SQL.AddCPU('x86_64');
  SQL.AddVersion('3.3.1',Date);
  SQL.AddCategory('Compiler/RTL');
end;


procedure TTestAnalyst.AnalyseLog(const aLines: array of String; aDate: TDateTime);

var
  lConfig : TDigestConfig;
  lData : TTestRunData;
  lLog : TStringList;
  lAnalyst : TDBDigestAnalyzer;

begin
  lConfig:=Default(TDigestConfig);
  lData:=Default(TTestRunData);
  lData.OS:='linux';
  lData.CPU:='x86_64';
  lData.Version:='3.3.1';
  lData.Date:=aDate;
  lData.logfile:=GetTempFileName;
  lAnalyst:=Nil;
  lLog:=TStringList.Create;
  try
    lLog.AddStrings(aLines);
    lLog.SaveToFile(lData.logfile);
    lAnalyst:=TDBDigestAnalyzer.Create(SQL,'');
    lAnalyst.Analyse(lConfig,lData);
  finally
    lAnalyst.Free;
    lLog.Free;
    DeleteFile(lData.logfile);
  end;
end;


procedure TTestAnalyst.TestRenamed;

begin
  AddPlatformData;
  AnalyseLog([successfully_compiled+'old.pp',successfully_run+'old.pp'],Date-2);
  SQL.RenameTest('old.pp','new.pp');
  AnalyseLog([successfully_compiled+'old.pp',failed_to_run+'old.pp'],Date-1);
  AnalyseLog([successfully_compiled+'new.pp',successfully_run+'new.pp'],Date);
  AssertEquals('Tests',1,TDBHelper.CountRecords('TESTS'));
  AssertEquals('Successful results',2,CountResults('new.pp',stSuccessFullyRun));
  AssertEquals('Failed results',1,CountResults('new.pp',stFailedToRun));
end;


procedure TTestAnalyst.TestRenamedSameTest;

const
  SNewestResult = 'TESTRESULTS inner join TESTRUN on (TR_TESTRUN_FK=TU_ID)';

  procedure CheckResult(const aMsg : String; aStatus : TTestStatus; aDate : TDateTime);

  begin
    AssertEquals(aMsg,1,TDBHelper.CountRecords(SNewestResult,Format('(TU_DATE=''%s'') and (TR_RESULT=%d)',[TTestSQL.SQLDate(aDate),Ord(aStatus)])));
    AssertEquals(aMsg+', one result',1,TDBHelper.CountRecords(SNewestResult,Format('(TU_DATE=''%s'')',[TTestSQL.SQLDate(aDate)])));
  end;

begin
  AddPlatformData;
  SQL.RenameTest('a.pp','new.pp');
  SQL.RenameTest('b.pp','new.pp');
  AnalyseLog([successfully_compiled+'a.pp',failed_to_run+'a.pp',successfully_compiled+'b.pp',successfully_run+'b.pp'],Date-4);
  CheckResult('Failure before success',stFailedToRun,Date-4);
  AssertEquals('Totals',1,TDBHelper.CountRecords('TESTRUN','(TU_SUCCESSFULLYRUN=1) and (TU_FAILEDTORUN=1) and (TU_SUCCESFULLYCOMPILED=0)'));
  AnalyseLog([successfully_compiled+'a.pp',failed_to_run+'a.pp',successfully_compiled+'b.pp',successfully_run+'b.pp'],Date-3);
  AssertEquals('Unchanged failure is not added',1,TDBHelper.CountRecords('TESTRESULTS'));
  AnalyseLog([successfully_compiled+'a.pp',successfully_run+'a.pp',skipping_other_cpu+'b.pp'],Date-2);
  CheckResult('Success before skipped',stSuccessFullyRun,Date-2);
  AnalyseLog([successfully_compiled+'a.pp',successfully_run+'a.pp',failed_to_compile+'b.pp'],Date-1);
  CheckResult('Success before failure',stFailedToCompile,Date-1);
  AssertEquals('Tests',1,TDBHelper.CountRecords('TESTS'));
end;


procedure TTestAnalyst.TestPUnitResults;

begin
  SQL.AddOS('linux');
  SQL.AddCPU('x86_64');
  SQL.AddVersion('3.3.1',Date);
  SQL.AddCategory('Compiler/RTL');
  AnalyseRun(False,True,Date-1);
  AssertEquals('Tests',4,TDBHelper.CountRecords('TESTS'));
  AssertEquals('Results of first run',4,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('Program',1,CountResults('p.pp',stSuccessFullyRun));
  AssertEquals('Successful test',1,CountResults('p.pp/S/B',stSuccessFullyRun));
  AssertEquals('Test with a quote',1,CountResults('p.pp/S/It''s',stSuccessFullyRun));
  AssertEquals('Inactive test',1,CountResults('p.pp/S/Off',stskippingRunTest));
  AssertEquals('Totals of first run',1,TDBHelper.CountRecords('TESTRUN','(TU_SUCCESSFULLYRUN=3) and (TU_SKIPPINGRUNTEST=1) and (TU_FAILEDTORUN=0)'));
  AnalyseRun(True,True,Date);
  AssertEquals('Only changed results are added',6,TDBHelper.CountRecords('TESTRESULTS'));
  AssertEquals('Failed program',1,CountResults('p.pp',stFailedToRun));
  AssertEquals('Failed test',1,CountResults('p.pp/S/B',stFailedToRun));
  AssertEquals('Log of the test',1,TDBHelper.CountRecords('TESTRESULTS','TR_LOG=''Not ''''equal'''''''));
  AssertEquals('Log of the program',1,TDBHelper.CountRecords('TESTRESULTS','TR_LOG like ''S/B: Not ''''equal''''%'''));
  AssertEquals('Totals of second run',1,TDBHelper.CountRecords('TESTRUN','(TU_SUCCESSFULLYRUN=1) and (TU_SKIPPINGRUNTEST=1) and (TU_FAILEDTORUN=2)'));
end;


procedure TTestAnalyst.TestPUnitDisabled;

begin
  SQL.AddOS('linux');
  SQL.AddCPU('x86_64');
  SQL.AddVersion('3.3.1',Date);
  SQL.AddCategory('Compiler/RTL');
  AnalyseRun(True,False,Date);
  AssertEquals('Tests',1,TDBHelper.CountRecords('TESTS'));
  AssertEquals('Failed program',1,CountResults('p.pp',stFailedToRun));
end;


begin
  Registertest(TTestAnalyst);

end.

