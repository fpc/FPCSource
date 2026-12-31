unit digestanalyst;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Generics.Collections, tsstring, tsutils, tstypes, tsdb, tspunit;

Type
  // Program configuration
  TDigestConfig = record
    databasename: string;
    host: string;
    username: string;
    password: string;
    port: integer;
    testsrcdir: string;
    relsrcdir: string;
    verbose: string;
    sql: string;
    punit: boolean;
    // Largest percentage of tests that can be marked as removed in one run, 0 to mark no tests
    removedlimit: integer;
  end;


  // Result of a test in the current run, and the name it was reported with
  TRunResult = record
    Name : string;
    Status : TTestStatus;
  end;
  TRunResults = specialize TDictionary<Integer,TRunResult>;
  TTestIDSet = specialize THashSet<Integer>;
  TTestNameSet = specialize THashSet<String>;

  { TDBDigestAnalyzer }

  TDBDigestAnalyzer = Class(TObject)
  private
    FDB : TTestSQL;
    LongLogFile : TStrings;
    UnknownLines : integer;
    UseLongLog : Boolean;
    FCurLongLogLine : Integer;
    FLongLogRestartCount : Integer;
    FPrefix : String;
    FPUnitLogs : TPUnitLogs;
    FRunResults : TRunResults;
    FSeenIDs : TTestIDSet;
    FSeenNames : TTestNameSet;
    // Call global verbose with prefix to message.
    procedure Verbose(aLevel : TVerboseLevel; const aMsg : string);
    // Get the execute log for a given test
    function GetExecuteLog(Line, FN: String): String;
    // Get the IDs from all config parameters: OS, Log,
    function GetIDs(var aData: TTestRunData): Boolean;
    // Check that all IDS needed for a test run are <>-1
    function CheckIDs(var aData: TTestRunData): Boolean;
    // process a log file.
    procedure Processfile(const aFileName: String; var aData: TTestRunData);
    // Save the result of the test with the given name.
    // If tests with different names have the same ID, the worst result is saved: failed, successful, skipped.
    function SaveNamedResult(const aName: String; var aResult: TTestResultData): Boolean;
    // Save the results of the tests in a punit test program. aResult has the data common to the whole testrun.
    procedure SavePUnitResults(const aProgram: String; aLog: TPUnitLog; aResult: TTestResultData; var aData: TTestRunData);
    // Can a missing test be marked as removed ? Not if its punit program is in the log without a complete set of results.
    function IsRemoved(const aName: String; aID: Integer): Boolean;
    // Save status stRemoved for the tests of this platform that do not occur in the log
    procedure SaveRemovedTests(const aData: TTestRunData; aLimit: Integer);
    // Update the test run statistics.
    procedure UpdateTestRun(const aData: TTestRunData);
    // Get contents from longlog
    function GetContentsFromLongLog(Line: String; out IsFOund : Boolean): String;
    // Get Log from file line
    function GetLog(Line, FN: String): String;
  public
    constructor Create(aDB : TTestSQL; const aPrefix : String);
    destructor Destroy; override;
    // Extract the status from a log line. Will change the log line.
    class function AnalyseLine(var Line: string; var Status: TTestStatus): Boolean;
    // Extract test filename from a log line
    class procedure ExtractTestFileName(var Line: string);
    // Analyse the file.
    procedure Analyse(aConfig : TDigestConfig; aData : TTestRunData);
    // Save test result. Return true if a NEW test result record was created (and the result must be counted)
    function SaveTestResult(var aResult: TTestResultData): Boolean;
    // DB connection to use
    property DB : TTestSQL read FDB;
  end;


implementation

constructor TDBDigestAnalyzer.Create(aDB: TTestSQL; const aPrefix: String);
begin
  FDB:=aDB;
  FPrefix:=aPrefix;
  FRunResults:=TRunResults.Create;
  FSeenIDs:=TTestIDSet.Create;
  FSeenNames:=TTestNameSet.Create;
end;

destructor TDBDigestAnalyzer.Destroy;
begin
  FRunResults.Free;
  FSeenIDs.Free;
  FSeenNames.Free;
  FPUnitLogs.Free;
  LongLogFile.Free;
  inherited Destroy;
end;

procedure TDBDigestAnalyzer.Verbose(aLevel: TVerboseLevel; const aMsg: string);
begin
  tsutils.Verbose(aLevel,FPrefix+aMsg);
end;

function TDBDigestAnalyzer.CheckIDs(var aData : TTestRunData): Boolean;

begin
  If aData.CategoryID=-1 then
    aData.CategoryID:=1;
  Result:=(aData.CPUID<>-1) and (aData.OSID<>-1) and (aData.VersionID<>-1);
  if Result then
    exit;
  If aData.CPUID=-1 then
    Verbose(V_WARNING,'NO ID for CPU "'+aData.CPU+'" found.');
  If aData.OSID=-1 then
    Verbose(V_WARNING,'NO ID for OS "'+aData.OS+'" found.');
  If aData.VersionID=-1 then
    Verbose(V_WARNING,'NO ID for version "'+aData.Version+'" found.');
end;

procedure TDBDigestAnalyzer.Analyse(aConfig: TDigestConfig; aData : TTestRunData);

begin
  FDB.RelSrcDir:=aConfig.relsrcdir;
  FDB.TestSrcDir:=aConfig.testsrcdir;
  FDB.LoadRenames;
  FRunResults.Clear;
  FSeenIDs.Clear;
  FSeenNames.Clear;
  if (aData.longlogfile<>'') and FileExists(aData.longlogfile) then
    begin
    LongLogFile:=TStringList.Create;
    LongLogFile.LoadFromFile(aData.longlogfile);
    UseLongLog:=LongLogFile.Count>0;
    end;
  if aConfig.punit then
    if UseLongLog then
      begin
      FPUnitLogs:=TPUnitLogs.Create;
      FPUnitLogs.Load(LongLogFile);
      end
    else
      Verbose(V_Warning,'The results of punit tests are not saved, they need a long log file');
  if not GetIDS(aData) then
    exit;
  ProcessFile(aData.logfile,aData);
  if aConfig.removedlimit>0 then
    SaveRemovedTests(aData,aConfig.removedlimit);
  UpdateTestRun(aData);
end;

function TDBDigestAnalyzer.GetIDs(var aData : TTestRunData): Boolean;


begin
  Result := False;
  aData.CPUID := FDB.GetCPUID(aData.CPU);
  aData.OSID := FDB.GetOSID(aData.OS);
  aData.VersionID := FDB.GetVersionID(aData.Version);
  if aData.Category='' then
    aData.Category:='Compiler/RTL';
  aData.CategoryID := FDB.GetCategoryID(aData.Category);
  aData.PlatformID := FDB.GetPlatformID(aData,True);
  If (Round(aData.Date)=0) then
    aData.Date:=Date;
  Result:=CheckIDS(aData);
  if not Result then
    Exit;
  aData.RunID:=FDB.GetRunID(aData);
  If (aData.RunID<>-1) then
    FDB.CleanTestRun(aData.RunID)
  else
    aData.RunID:=FDB.AddRun(aData);
  Result:=aData.RunID<>-1;
  if not Result then
    begin
    Verbose(V_Error,'Could not insert new testrun record!');
    exit;
    end;
end;

class procedure TDBDigestAnalyzer.ExtractTestFileName(var Line: string);

Var I : integer;

begin
  I:=Pos(' ',Line);
  If (I<>0) then
    Line:=Copy(Line,1,I-1);
end;

class function TDBDigestAnalyzer.AnalyseLine(var Line: string; var Status: TTestStatus): Boolean;

Var
  TS : TTestStatus;

begin
  Result:=False;
  For TS:=FirstStatus to LastStatus do
    begin
    Result:=Pos(StatusText[TS],Line)=1;
    If Result then
      begin
      Status:=TS;
      Delete(Line,1,Length(StatusText[TS]));
      ExtractTestFileName(Line);
      Break;
      end;
    end;
end;

const
   SeparationLine = '>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>';

function TDBDigestAnalyzer.GetContentsFromLongLog(Line: String; out IsFOund : Boolean): String;

  Function GetLongLogLine : String;
  begin
    Result:=LongLogFile[FCurLongLogLine];
    Inc(FCurLongLogLine);
  end;

  Function HaveLongLogLine : Boolean; inline;
  begin
    Result:=FCurLongLogLine<LongLogFile.Count;
  end;

var
  S : String;
  IsFirst : boolean;
  InternalErrorPos : Integer;

begin
  Result:='';
  IsFound:=False;
  { The "internalerror generated" message is not present in compilation log }
  InternalErrorPos:=pos(' internalerror generated',Line);
  if (InternalErrorPos>0) then
    begin
    Line:=Copy(Line,1,InternalErrorPos-1);
    end;IsFirst:=true;
   IsFound:=false;
  While HaveLongLogLine do
    begin
      S:=GetLongLogLine;
      if FCurLongLogLine=1 then
        begin
          { At start of file there is a separation line }
          if (pos(Line,S)=0) and (pos(SeparationLine,S)>=1) then
            S:=GetLongLogLine
        end;
      if pos(Line,S)>=1 then
        begin
          IsFound:=true;
          while HaveLongLogLine do
            begin
              S:=GetLongLogLine;
              { End of file marker }
              if (Not HaveLongLogLine) or (pos(SeparationLine,S)=1) then
                begin
                { Do not skip separation line, if it also contains something else }
                if HaveLongLogLine and (S<>SeparationLine) and (FCurlonglogline>0) then
                  begin
                  Verbose(V_Warning,'Line "'+S+'" is not a pure separation line');
                  Dec(FCurlonglogline);
                  end;
                exit;
                end;

              if length(Result)<MaxLogSize then
                Result:=Result+S+LineEnding;
              if pos(SeparationLine,S)>1 then
                exit;
            end;
        end
      else if IsFirst then
        begin
          Verbose(V_Warning,'Line "'+Line+'" not found as next "'+S+'"');
          IsFirst:=false;
        end;
    end;
  if not IsFound then
    begin
    Verbose(V_Warning,'Line "'+Line+'" not found. Starting over');
    FCurlongLogLine:=0; // Reset
    Inc(FLongLogRestartCount);
    end;
end;

function TDBDigestAnalyzer.GetLog(Line, FN: String): String;

var
  IsFound : boolean;

begin
  if UseLongLog then
    begin
    Result:=GetContentsFromLongLog(Line,IsFound);
    if not IsFound then
      Result:=GetContentsFromLongLog(Line,IsFound);
    exit;
    end;
  FN:=ChangeFileExt(FN,'.log');
  { packages tests have ../ replaced by root/ }
  if not FileExists(FN) and (Copy(FN,1,3)='../') then
    FN:='root/'+Copy(FN,4,length(FN));
  If FileExists(FN) then
    Result:=GetFileContents(FN)
  else
    begin
      Verbose(V_Warning,'File "'+FN+'" not found');
      Result:='';
    end;
end;

function TDBDigestAnalyzer.GetExecuteLog(Line, FN: String): String;

var
  IsFound : Boolean;

begin
  if UseLongLog then
    begin
    Result:=GetContentsFromLongLog(Line,IsFound);
    if not IsFound then
      Result:=GetContentsFromLongLog(Line,IsFound);
    exit;
    end;
  FN:=ChangeFileExt(FN,'.elg');
  { packages tests have ../ replaced by root/ }
  if not FileExists(FN) and (Copy(FN,1,3)='../') then
    FN:='root/'+Copy(FN,4,length(FN));
  If FileExists(FN) then
    Result:=GetFileContents(FN)
  else
    begin
      Verbose(V_Warning,'File "'+FN+'" not found');
      Result:='';
    end;
end;

function TDBDigestAnalyzer.SaveTestResult(var aResult: TTestResultData): Boolean;

var
  lLast : TTestResultData;
  lNewID : Int64;

begin
  Result:=False;
  // Get last result for this test.
  lLast:=FDB.GetLastTestResult(aResult.TestID,aResult.PlatformID);
  if (aResult.Date<lLast.Date) then
    exit; // Do not save earlier results
  if not aResult.ResultDiffers(lLast) then
    exit; // do not save identical results
  // Need to save.
  lNewID:=FDB.AddTestResult(aResult);
  aResult.ID:=lNewId;
  // Save current in lastresult
  Result:=(LLast.ID<>lNewID);
  if Result then
    begin
    // When new, save previous.
    FDB.AddLastResult(aResult.TestID,aResult.PlatformID,lNewID);
    FDB.AddPreviousResult(aResult.TestID,aResult.PlatformID,LLast.ID);
    end;
end;

function TDBDigestAnalyzer.SaveNamedResult(const aName: String; var aResult: TTestResultData): Boolean;

  function Severity(aStatus : TTestStatus) : Integer;

  begin
    if TestSkipped[aStatus] then
      Result:=0
    else
      Result:=1+Ord(TestFailed[aStatus]);
  end;

var
  lOther : TRunResult;

begin
  Result:=False;
  if FRunResults.TryGetValue(aResult.TestID,lOther)
     and (lOther.Name<>aName)
     and (Severity(aResult.TestResult)<=Severity(lOther.Status)) then
    exit;
  lOther.Name:=aName;
  lOther.Status:=aResult.TestResult;
  FRunResults.AddOrSetValue(aResult.TestID,lOther);
  Result:=SaveTestResult(aResult);
end;


procedure TDBDigestAnalyzer.SavePUnitResults(const aProgram: String; aLog: TPUnitLog; aResult: TTestResultData;
  var aData: TTestRunData);

var
  I : Integer;
  lName : String;

begin
  For I:=0 to aLog.Count-1 do
    begin
    lName:=aProgram+'/'+aLog[I].Name;
    aResult.ID:=0;
    aResult.TestID:=FDB.RequireTestID(lName,aProgram);
    if aResult.TestID=-1 then
      begin
      Verbose(V_Warning,'No test ID: "'+lName+'", skipping');
      Continue;
      end;
    FSeenIDs.Add(aResult.TestID);
    aResult.TestResult:=aLog[I].Status;
    aResult.Log:=Copy(aLog[I].Log,1,MaxLogSize);
    SaveNamedResult(lName,aResult);
    Inc(aData.StatusCount[aResult.TestResult]);
    end;
end;

procedure TDBDigestAnalyzer.Processfile(const aFileName: String; var aData: TTestRunData);

var
  lPUnitLog : TPUnitLog;
  logfile : TStrings;
  fullline,line,prevLine : string;
  TS : TTestStatus;
  lSameTest : Boolean;
  lPrev,lResult : TTestResultData;

begin
  lPrev:=Default(TTestResultData);
  lResult:=Default(TTestResultData);
  // init data common to the whole testrun
  lResult.RunID:=aData.RunID;
  lResult.PlatFormID:=aData.PlatFormID;
  lResult.Date:=aData.Date;
  lPrev.RunID:=aData.RunID;
  lPrev.PlatformID:=aData.PlatformID;
  lPrev.TestID:=-1; // Init no test
  lPrev.Date:=aData.Date;
  for TS in TTestStatus do
    aData.StatusCount[TS]:=0;
  PrevLine:='';
  logfile:=TStringList.Create;
  try
    LogFile.Capacity:=20000;
    LogFile.LoadFromFile(aFileName);
    For FullLine in LogFile do
      begin
        line:=fullline;
        TS:=stInvalid;
        lResult.TestResult:=TS;
        If not AnalyseLine(line,TS) then
          begin
          Inc(UnknownLines);
          Verbose(V_Warning,'Unknown line: "'+fullline+'"');
          end
        else
          begin
          Verbose(V_NORMAL,'Analysing result for test '+fullLine);
          lResult.TestID:=FDB.RequireTestID(line);
          if lResult.TestID=-1 then
            begin
            Verbose(V_Warning,'No test ID: "'+fullline+'", skipping');
            Continue;
            end;
          FSeenIDs.Add(lResult.TestID);
          FSeenNames.Add(line);
          lSameTest:=(lPrev.TestID<>-1) and (line=PrevLine);
          If ExpectRun[TS] then
            begin
            { Count multiple compilation only once,
              will be decremented later unless test is orphan }
            if not lSameTest then
              Inc(aData.StatusCount[TS]);
            // We expect a log line with log result, save info in lPrev
            lPrev.TestResult:=TS;
            lPrev.TestID:=lResult.TestID;
            PrevLine:=line;
            end
          else
            begin
            // New test, insert previous result
            if (lPrev.TestID<>-1)
               and ExpectRun[lPrev.TestResult]
               and not lSameTest then
              begin
              { This can only happen if a Successfully compiled message
                is not followed by any other line about the same test }
              SaveNamedResult(prevline,lPrev);
              Verbose(V_Warning,'Orphaned test: "'+prevline+'"');
              end;
            { Remove previous count if same test appears once more }
            if lSameTest then
              Dec(aData.StatusCount[lprev.testResult]);
            // same test, so now we have run result
            lPrev.TestID:=-1;
            lResult.TestResult:=TS;
            If (lResult.TestID<>-1) then
              begin
              lPUnitLog:=Nil;
              if Assigned(FPUnitLogs) and (TS in [stSuccessFullyRun,stFailedToRun]) then
                lPUnitLog:=FPUnitLogs.Find(line);
              If Not (TestOK[TS] or TestSkipped[TS]) then
                begin
                  lResult.Log:=GetExecuteLog(Fullline,Line);
                  if pos(failed_to_compile,lResult.Log)=1 then
                    lResult.Log:=GetLog(Fullline,Line);
                  if Assigned(lPUnitLog) then
                    lResult.Log:=Copy(lPUnitLog.GetFailures,1,MaxLogSize);
                end
              else
                lResult.Log:='';
              if SaveNamedResult(line,lResult) then
                Verbose(V_Debug,'New result '+StatusText[lResult.TestResult]+' for line '+line);
              Inc(aData.StatusCount[TS]);
              lPrev.TestResult:=TS;
              lPrev.TestID:=lResult.TestID;
              PrevLine:=line;
              if Assigned(lPUnitLog) then
                SavePUnitResults(line,lPUnitLog,lResult,aData);
              end;
            end
          end
      end;
  finally
    Logfile.Free;
  end;
end;

function TDBDigestAnalyzer.IsRemoved(const aName: String; aID: Integer): Boolean;

var
  lProgram : String;
  lLog : TPUnitLog;

begin
  Result:=not FSeenIDs.Contains(aID);
  if not Result then
    exit;
  lProgram:=PUnitProgramName(aName);
  if (lProgram=aName) or not FSeenNames.Contains(lProgram) then
    exit;
  lLog:=Nil;
  if Assigned(FPUnitLogs) then
    lLog:=FPUnitLogs.Find(lProgram);
  Result:=Assigned(lLog) and lLog.Complete;
end;


procedure TDBDigestAnalyzer.SaveRemovedTests(const aData: TTestRunData; aLimit: Integer);

var
  I,lTotal : Integer;
  lTests : TStringList;
  lResult : TTestResultData;

begin
  if FSeenIDs.Count=0 then
    exit;
  if FDB.HaveNewerRun(aData.PlatformID,aData.Date) then
    begin
    Verbose(V_Warning,'There is a newer run for this platform, removed tests are not marked');
    exit;
    end;
  lTests:=TStringList.Create;
  try
    FDB.GetRunTests(aData.RunID,lTests);
    lTotal:=lTests.Count;
    For I:=lTests.Count-1 downto 0 do
      if not IsRemoved(lTests[I],PtrInt(lTests.Objects[I])) then
        lTests.Delete(I);
    if lTests.Count=0 then
      exit;
    if lTests.Count*100>lTotal*aLimit then
      begin
      Verbose(V_Warning,Format('%d of %d tests are missing, more than %d%%: they are not marked as removed',[lTests.Count,lTotal,aLimit]));
      exit;
      end;
    lResult:=Default(TTestResultData);
    lResult.RunID:=aData.RunID;
    lResult.PlatformID:=aData.PlatformID;
    lResult.Date:=aData.Date;
    lResult.TestResult:=stRemoved;
    For I:=0 to lTests.Count-1 do
      begin
      Verbose(V_Normal,'Test was removed: '+lTests[I]);
      lResult.TestID:=PtrInt(lTests.Objects[I]);
      lResult.ID:=0;
      SaveTestResult(lResult);
      end;
  finally
    lTests.Free;
  end;
end;


procedure TDBDigestAnalyzer.UpdateTestRun(const aData : TTestRunData);

begin
  FDB.UpdateTestRun(aData);
end;


end.

