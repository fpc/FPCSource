unit tcanalyst;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, sqldb, digestanalyst, pqconnection, tcsetup, tctestsql, tsutils, tsdb, tstypes, tsstring, tcgit;

type

  { TTestAnalyst }

  TTestAnalyst = class(TTestBaseSQLCase)
  private
    FAnalyst: TDBDigestAnalyzer;
    FSQL: TTestSQL;
    FGitDir: String;
    FRevision: String;
  protected
    function GetSQL: TTestSQL; override;
    // Analyse a run of one punit program with 3 tests, of which 1 fails if aFailed is True
    procedure AnalyseRun(aFailed, aPUnit: Boolean; aDate: TDateTime);
    // Analyse a run with the given lines in the log and long log, tests can be marked as removed up to a percentage of aLimit
    procedure AnalyseLog(const aLines, aLongLines: array of String; aDate: TDateTime; aLimit: Integer);
    // Analyse a run with the given lines in the log
    procedure AnalyseLog(const aLines: array of String; aDate: TDateTime; aLimit: Integer = 0);
    // Number of tests shown for the run on the given date
    function CountRunTests(aDate: TDateTime): Integer;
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
    procedure TestUnknownCPU;
    procedure TestPUnitResults;
    procedure TestPUnitDisabled;
    procedure TestRenamed;
    procedure TestRenamedSameTest;
    procedure TestRemoved;
    procedure TestRemovedLimit;
    procedure TestRemovedOtherPlatform;
    procedure TestRemovedRenamed;
    procedure TestRemovedPUnit;
    procedure TestRemovedSources;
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


procedure TTestAnalyst.AnalyseLog(const aLines, aLongLines: array of String; aDate: TDateTime; aLimit: Integer);

var
  lConfig : TDigestConfig;
  lData : TTestRunData;
  lLog : TStringList;
  lAnalyst : TDBDigestAnalyzer;

begin
  lConfig:=Default(TDigestConfig);
  lConfig.removedlimit:=aLimit;
  lConfig.relsrcdir:='tests/';
  lConfig.gitdir:=FGitDir;
  lData:=Default(TTestRunData);
  lData.OS:='linux';
  lData.CPU:='x86_64';
  lData.Version:='3.3.1';
  lData.TestsRevision:=FRevision;
  lData.RTLRevision:=FRevision;
  lData.PackagesRevision:=FRevision;
  lData.Date:=aDate;
  lData.logfile:=GetTempFileName;
  lAnalyst:=Nil;
  lLog:=TStringList.Create;
  try
    lLog.AddStrings(aLines);
    lLog.SaveToFile(lData.logfile);
    if Length(aLongLines)>0 then
      begin
      lConfig.punit:=True;
      lData.longlogfile:=GetTempFileName;
      lLog.Clear;
      lLog.AddStrings(aLongLines);
      lLog.SaveToFile(lData.longlogfile);
      end;
    lAnalyst:=TDBDigestAnalyzer.Create(SQL,'');
    lAnalyst.Analyse(lConfig,lData);
  finally
    lAnalyst.Free;
    lLog.Free;
    DeleteFile(lData.logfile);
    if lData.longlogfile<>'' then
      DeleteFile(lData.longlogfile);
  end;
end;


procedure TTestAnalyst.TestUnknownCPU;

var
  lConfig : TDigestConfig;
  lData : TTestRunData;

begin
  AddPlatformData;
  lConfig:=Default(TDigestConfig);
  lData:=Default(TTestRunData);
  lData.OS:='linux';
  lData.CPU:='nocpu';
  lData.Version:='3.3.1';
  lData.Date:=Date;
  AssertFalse('Run is not imported',Analyst.Analyse(lConfig,lData));
  AssertEquals('No run added',0,TDBHelper.CountRecords('TESTRUN'));
end;


procedure TTestAnalyst.AnalyseLog(const aLines: array of String; aDate: TDateTime; aLimit: Integer);

begin
  AnalyseLog(aLines,[],aDate,aLimit);
end;


function TTestAnalyst.CountRunTests(aDate: TDateTime): Integer;

var
  lTests : TStringList;

begin
  lTests:=TStringList.Create;
  try
    SQL.GetRunTests(TDBHelper.IDQuery(Format('select TU_ID from TESTRUN where TU_DATE=''%s''',[TTestSQL.SQLDate(aDate)])),lTests);
    Result:=lTests.Count;
  finally
    lTests.Free;
  end;
end;


procedure TTestAnalyst.TestRemoved;

begin
  AddPlatformData;
  AnalyseLog([failed_to_compile+'a.pp',skipping_other_cpu+'b.pp',successfully_compiled+'c.pp'],Date-4,50);
  AnalyseLog([skipping_other_cpu+'b.pp',successfully_compiled+'c.pp'],Date-3,50);
  AssertEquals('Removed',1,CountResults('a.pp',stRemoved));
  AssertEquals('Skipped test and test without run result are not removed',1,TDBHelper.CountRecords('TESTRESULTS',Format('TR_RESULT=%d',[Ord(stRemoved)])));
  AssertEquals('Tests in the run before the removal',2,CountRunTests(Date-4));
  AssertEquals('Tests in the run with the removal',1,CountRunTests(Date-3));
  AnalyseLog([skipping_other_cpu+'b.pp',successfully_compiled+'c.pp'],Date-2,50);
  AssertEquals('Marked once',1,CountResults('a.pp',stRemoved));
  AnalyseLog([skipping_other_cpu+'b.pp',successfully_compiled+'c.pp'],Date-3,50);
  AssertEquals('Not marked if there is a newer run',0,CountResults('a.pp',stRemoved));
  AnalyseLog([skipping_other_cpu+'b.pp',successfully_compiled+'c.pp'],Date-2,50);
  AssertEquals('Marked in a run that is imported again',1,CountResults('a.pp',stRemoved));
  AnalyseLog([failed_to_compile+'a.pp',skipping_other_cpu+'b.pp'],Date-1,50);
  AssertEquals('Test is back',2,CountResults('a.pp',stFailedToCompile));
  AssertEquals('Tests with the test that is back',2,CountRunTests(Date-1));
end;


procedure TTestAnalyst.TestRemovedLimit;

begin
  AddPlatformData;
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp',successfully_run+'c.pp',successfully_run+'d.pp'],Date-5,25);
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp'],Date-4,49);
  AssertEquals('More than the limit',0,CountResults('c.pp',stRemoved));
  AnalyseLog([],Date-3,100);
  AssertEquals('Empty log',0,CountResults('c.pp',stRemoved));
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp'],Date-2,0);
  AssertEquals('Disabled',0,CountResults('c.pp',stRemoved));
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp'],Date-1,50);
  AssertEquals('Equal to the limit',1,CountResults('c.pp',stRemoved));
  AssertEquals('Equal to the limit, other test',1,CountResults('d.pp',stRemoved));
end;


procedure TTestAnalyst.TestRemovedOtherPlatform;

begin
  AddPlatformData;
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp'],Date-2,50);
  TDBHelper.ExecSQL('update TESTVERSION set TV_VERSION=''3.2.3''');
  SQL.AddVersion('3.3.1',Date);
  AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp'],Date-1,50);
  AnalyseLog([successfully_run+'a.pp'],Date,50);
  AssertEquals('Removed for one version',1,CountResults('b.pp',stRemoved));
  AssertEquals('Test remains for the other version',2,CountRunTests(Date-2));
end;


procedure TTestAnalyst.TestRemovedRenamed;

begin
  AddPlatformData;
  AnalyseLog([successfully_run+'old.pp',successfully_run+'b.pp'],Date-3,50);
  AnalyseLog([successfully_run+'new.pp',successfully_run+'b.pp'],Date-2,50);
  AssertEquals('Old name removed',1,CountResults('old.pp',stRemoved));
  SQL.RenameTest('old.pp','new.pp');
  AssertEquals('No removal after the rename',0,TDBHelper.CountRecords('TESTRESULTS',Format('TR_RESULT=%d',[Ord(stRemoved)])));
  AnalyseLog([successfully_run+'old.pp',successfully_run+'b.pp'],Date-1,50);
  AssertEquals('Old name in the log',0,CountResults('new.pp',stRemoved));
  AssertEquals('Tests',2,CountRunTests(Date-1));
end;


procedure TTestAnalyst.TestRemovedPUnit;

const
  SRun = '#punit'#9'run'#9'%d';
  SStart = '#punit'#9'start'#9'S/%s';
  SOK = '#punit'#9'ok'#9'S/%s'#9'0';

begin
  AddPlatformData;
  AnalyseLog([successfully_run+'p.pp',successfully_run+'q.pp'],
             [successfully_run+'p.pp',Format(SRun,[2]),Format(SStart,['A']),Format(SOK,['A']),Format(SStart,['B']),Format(SOK,['B'])],Date-5,50);
  AssertEquals('Tests',4,CountRunTests(Date-5));
  AnalyseLog([successfully_run+'p.pp',successfully_run+'q.pp'],Date-4,50);
  AssertEquals('Without punit results',4,CountRunTests(Date-4));
  AnalyseLog([failed_to_compile+'p.pp',successfully_run+'q.pp'],[failed_to_compile+'p.pp'],Date-3,50);
  AssertEquals('Program does not compile',4,CountRunTests(Date-3));
  AnalyseLog([failed_to_run+'p.pp',successfully_run+'q.pp'],
             [failed_to_run+'p.pp',Format(SRun,[2]),Format(SStart,['A'])],Date-2,50);
  AssertEquals('Program stopped',4,CountRunTests(Date-2));
  AnalyseLog([successfully_run+'p.pp',successfully_run+'q.pp'],
             [successfully_run+'p.pp',Format(SRun,[1]),Format(SStart,['A']),Format(SOK,['A'])],Date-1,50);
  AssertEquals('Test removed from the program',1,CountResults('p.pp/S/B',stRemoved));
  AssertEquals('Other tests remain',3,CountRunTests(Date-1));
  AnalyseLog([successfully_run+'q.pp'],Date,70);
  AssertEquals('Program removed',1,CountResults('p.pp',stRemoved));
  AssertEquals('Test of removed program',1,CountResults('p.pp/S/A',stRemoved));
end;


procedure TTestAnalyst.TestRemovedSources;

const
  SRun = '#punit'#9'run'#9'1';
  SStart = '#punit'#9'start'#9'S/A';
  SOK = '#punit'#9'ok'#9'S/A'#9'0';

var
  lRepo : TTestRepository;
  lAll,lSome : String;

begin
  AddPlatformData;
  lRepo:=TTestRepository.Create;
  try
    lRepo.CheckGit(Self);
    lAll:=lRepo.Commit(['tests/a.pp','tests/b.pp','tests/c.pp','tests/old.pp','rtl/tests/p.pp','packages/x.pp']);
    lSome:=lRepo.Commit(['tests/a.pp','tests/b.pp','rtl/tests/q.pp','packages/x.pp']);
    FGitDir:=lRepo.Dir;
    FRevision:=lAll;
    AnalyseLog([successfully_run+'a.pp',successfully_run+'b.pp',successfully_run+'c.pp',successfully_run+'old.pp',successfully_run+'../rtl/tests/p.pp'],
               [successfully_run+'../rtl/tests/p.pp',SRun,SStart,SOK],Date-5,1);
    SQL.RenameTest('old.pp','../rtl/tests/q.pp/S/New');
    AssertEquals('All tests',6,CountRunTests(Date-5));
    AnalyseLog([successfully_run+'a.pp'],Date-4,100);
    AssertEquals('Files exist, old name included',6,CountRunTests(Date-4));
    FRevision:='1234567';
    AnalyseLog([successfully_run+'a.pp'],Date-3,1);
    AssertEquals('Unknown revision uses the limit',6,CountRunTests(Date-3));
    FRevision:=lSome;
    AnalyseLog([successfully_run+'a.pp'],Date-2,1);
    AssertEquals('File removed, more than the limit',1,CountResults('c.pp',stRemoved));
    AssertEquals('Program removed',1,CountResults('../rtl/tests/p.pp',stRemoved));
    AssertEquals('Test of removed program',1,CountResults('../rtl/tests/p.pp/S/A',stRemoved));
    AssertEquals('File of the test that was not run',0,CountResults('b.pp',stRemoved));
    AssertEquals('Program of the test that was not run',0,CountResults('../rtl/tests/q.pp/S/New',stRemoved));
    AnalyseLog([successfully_run+'a.pp',successfully_run+'../rtl/tests/q.pp'],[successfully_run+'../rtl/tests/q.pp',SRun,SStart,SOK],Date-1,1);
    AssertEquals('Test removed from its program',1,CountResults('../rtl/tests/q.pp/S/New',stRemoved));
  finally
    lRepo.Free;
    FGitDir:='';
    FRevision:='';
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

