{
    This file is part of the Free Pascal test suite.
    Reads the line format of punit from test output and from long logs.
    See the file COPYING.FPC, included in this distribution.
 **********************************************************************}
unit tspunit;

{$mode objfpc}
{$h+}

interface

uses
  classes, sysutils, tstypes;

const
  // Option that selects the line format
  PUnitLineOption = '--format=lines';

type
  // Result of a single test
  TPUnitResult = record
    Name : string;
    Status : TTestStatus;
    Log : string;
  end;
  TPUnitResultArray = array of TPUnitResult;

  { TPUnitLog }

  // Results in the output of one test program
  TPUnitLog = class
  private
    FResults : TPUnitResultArray;
    FCount : Integer;
    FPlanned : Integer;
    FStarted : Integer;
    FSuiteErrors : TStringList;
    FOther : TStringList;
    FHasRecords : Boolean;
    procedure AddResult(const aName : string; aStatus : TTestStatus; const aLog : string);
    procedure FinishResult(const aName : string; aStatus : TTestStatus; const aLog : string);
    function GetComplete : Boolean;
    function GetNotRun : Integer;
    function GetResult(aIndex : Integer) : TPUnitResult;
    procedure ProcessRecord(const aRecord : string);
  public
    // Create an empty log
    constructor Create;
    // Free the results
    destructor Destroy; override;
    // Process a line of output
    procedure AddLine(const aLine : string);
    // Failed tests and suites, the number of tests that were not run, and the output that is not a punit record
    function GetFailures : string;
    // True if the output contains punit records
    property HasRecords : Boolean read FHasRecords;
    // Number of test results
    property Count : Integer read FCount;
    // Results in the order of the output
    property Results[aIndex : Integer] : TPUnitResult read GetResult; default;
    // Number of active tests that were not started
    property NotRun : Integer read GetNotRun;
    // True if all active tests were started
    property Complete : Boolean read GetComplete;
  end;

  { TPUnitLogs }

  // The punit results in a long log, by test program
  TPUnitLogs = class
  private
    FLogs : TStringList;
  public
    // Create an empty list
    constructor Create;
    // Free all logs
    destructor Destroy; override;
    // Read all programs with punit records from a long log
    procedure Load(aLongLog : TStrings);
    // Log of the given test program, Nil if it has no punit records
    function Find(const aProgram : string) : TPUnitLog;
  end;

// Position of a punit record in a line, 0 if there is none
function PUnitRecordPos(const aLine : string) : Integer;
// File name of the test program in the name of a punit test. Other names are returned unchanged
function PUnitProgramName(const aTestName : string) : string;

implementation

uses
  tsstring;

const
  PUnitMarker = '#punit'#9;


function PUnitRecordPos(const aLine : string) : Integer;

begin
  Result:=Pos(PUnitMarker,aLine);
end;


function PUnitProgramName(const aTestName : string) : string;

var
  lExt : string;
  p : Integer;

begin
  Result:=aTestName;
  for lExt in ['.pp/','.pas/'] do
    begin
    p:=Pos(lExt,aTestName);
    if p>0 then
      exit(Copy(aTestName,1,p+Length(lExt)-2));
    end;
end;


// Replace the escape sequences in a field
function Unescape(const aField : string) : string;

var
  i : Integer;

begin
  Result:='';
  i:=1;
  while i<=Length(aField) do
    begin
    if (aField[i]='\') and (i<Length(aField)) then
      begin
      Inc(i);
      case aField[i] of
        't' : Result:=Result+#9;
        'n' : Result:=Result+#10;
        'r' : Result:=Result+#13;
      else
        Result:=Result+aField[i];
      end;
      end
    else
      Result:=Result+aField[i];
    Inc(i);
    end;
end;

{ TPUnitLog }

constructor TPUnitLog.Create;

begin
  FSuiteErrors:=TStringList.Create;
  FOther:=TStringList.Create;
end;


destructor TPUnitLog.Destroy;

begin
  FSuiteErrors.Free;
  FOther.Free;
  inherited Destroy;
end;


function TPUnitLog.GetResult(aIndex : Integer) : TPUnitResult;

begin
  if (aIndex<0) or (aIndex>=FCount) then
    raise ERangeError.CreateFmt('Invalid punit result index: %d',[aIndex]);
  Result:=FResults[aIndex];
end;


function TPUnitLog.GetComplete : Boolean;

begin
  Result:=(FPlanned>0) and (FStarted>=FPlanned);
end;


function TPUnitLog.GetNotRun : Integer;

begin
  Result:=FPlanned-FStarted;
  if Result<0 then
    Result:=0;
end;


procedure TPUnitLog.AddResult(const aName : string; aStatus : TTestStatus; const aLog : string);

begin
  if FCount=Length(FResults) then
    SetLength(FResults,FCount*2+16);
  FResults[FCount].Name:=aName;
  FResults[FCount].Status:=aStatus;
  FResults[FCount].Log:=aLog;
  Inc(FCount);
end;


// Set the result of the test that was started last
procedure TPUnitLog.FinishResult(const aName : string; aStatus : TTestStatus; const aLog : string);

begin
  if (FCount=0) or (FResults[FCount-1].Name<>aName) then
    AddResult(aName,aStatus,aLog)
  else
    begin
    FResults[FCount-1].Status:=aStatus;
    FResults[FCount-1].Log:=aLog;
    end;
end;


procedure TPUnitLog.ProcessRecord(const aRecord : string);

var
  lFields : TStringArray;

  function Field(aIndex : Integer) : string;

  begin
    Result:='';
    if aIndex<Length(lFields) then
      Result:=Unescape(lFields[aIndex]);
  end;

begin
  FHasRecords:=True;
  lFields:=aRecord.Split([#9]);
  case Field(0) of
    'run' :
      FPlanned:=StrToIntDef(Field(1),0);
    'start' :
      begin
      Inc(FStarted);
      AddResult(Field(1),stFailedToRun,'Test did not finish');
      end;
    'ok' :
      FinishResult(Field(1),stSuccessFullyRun,'');
    'fail',
    'error' :
      FinishResult(Field(1),stFailedToRun,Field(3));
    'ignored' :
      FinishResult(Field(1),stskippingRunTest,Field(3));
    'empty' :
      FinishResult(Field(1),stskippingRunTest,'Not implemented');
    'inactive' :
      AddResult(Field(1),stskippingRunTest,'Inactive');
    'abort' :
      FinishResult(Field(1),stFailedToRun,'Program stopped in this test, exit code '+Field(2));
    'setupfail' :
      FSuiteErrors.Add('Setup of suite '+Field(1)+' failed: '+Field(2));
    'teardownfail' :
      FSuiteErrors.Add('Teardown of suite '+Field(1)+' failed: '+Field(2));
  end;
end;


procedure TPUnitLog.AddLine(const aLine : string);

var
  p : Integer;

begin
  p:=PUnitRecordPos(aLine);
  if p=0 then
    FOther.Add(aLine)
  else
    begin
    if p>1 then
      FOther.Add(Copy(aLine,1,p-1));
    ProcessRecord(Copy(aLine,p+Length(PUnitMarker),Length(aLine)));
    end;
end;


function TPUnitLog.GetFailures : string;

var
  i : Integer;

begin
  Result:='';
  for i:=0 to FCount-1 do
    if TestFailed[FResults[i].Status] then
      Result:=Result+FResults[i].Name+': '+FResults[i].Log+LineEnding;
  Result:=Result+FSuiteErrors.Text;
  if NotRun>0 then
    Result:=Result+'Tests that were not run: '+IntToStr(NotRun)+LineEnding;
  Result:=Result+FOther.Text;
end;

{ TPUnitLogs }

constructor TPUnitLogs.Create;

begin
  FLogs:=TStringList.Create;
  FLogs.OwnsObjects:=True;
  FLogs.CaseSensitive:=True;
  FLogs.Sorted:=True;
end;


destructor TPUnitLogs.Destroy;

begin
  FLogs.Free;
  inherited Destroy;
end;


function TPUnitLogs.Find(const aProgram : string) : TPUnitLog;

var
  i : Integer;

begin
  Result:=nil;
  if FLogs.Find(aProgram,i) then
    Result:=TPUnitLog(FLogs.Objects[i]);
end;


procedure TPUnitLogs.Load(aLongLog : TStrings);

var
  lLine,lName : string;
  lLog : TPUnitLog;
  p : Integer;

  // Store the current log if it has records, replacing a previous log of the same program
  procedure FinishLog;

  var
    i : Integer;

  begin
    if Assigned(lLog) then
      if lLog.HasRecords then
        begin
        if FLogs.Find(lName,i) then
          FLogs.Delete(i);
        FLogs.AddObject(lName,lLog);
        end
      else
        lLog.Free;
    lLog:=nil;
    lName:='';
  end;

  // Start a log if the line is the header of a program that was run
  procedure CheckHeader(const aLine : string);

  var
    lStatus : TTestStatus;

  begin
    for lStatus in [stSuccessFullyRun,stFailedToRun] do
      if Pos(StatusText[lStatus],aLine)=1 then
        begin
        lName:=Copy(aLine,Length(StatusText[lStatus])+1,Length(aLine));
        p:=Pos(' ',lName);
        if p>0 then
          SetLength(lName,p-1);
        lLog:=TPUnitLog.Create;
        end;
  end;

begin
  lLog:=nil;
  lName:='';
  try
    for lLine in aLongLog do
      begin
      p:=Pos(line_separation,lLine);
      if p>0 then
        begin
        if Assigned(lLog) and (p>1) then
          lLog.AddLine(Copy(lLine,1,p-1));
        FinishLog;
        end
      else if Assigned(lLog) then
        lLog.AddLine(lLine)
      else
        CheckHeader(lLine);
      end;
  finally
    FinishLog;
  end;
end;

end.
