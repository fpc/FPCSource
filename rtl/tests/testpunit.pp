{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ %SKIPTARGET=wasip1,wasip1threads }
{ Tests of punit.
  Each test starts this program again with --scenario=name, and checks the
  exit code and the output of that run. }
program testpunit;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$ifdef unix}
  UnixApi.CWString,
  {$endif}
  System.Classes, System.SysUtils, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$ifdef unix}
  cwstring,
  {$endif}
  Classes, SysUtils, punit;
{$ENDIF FPC_DOTTEDUNITS}

const
  ScenarioOption = '--scenario=';

var
  Setups, TearDowns : Integer;
  FinallyReached, EndReached : Boolean;
  WrongResults : String;
  PreviousTestStart : TTestStartHandler;

{ ---------------------------------------------------------------------
  Scenario tests
  ---------------------------------------------------------------------}

function BrokenSetup : TTestString;

begin
  Result:='broken setup';
end;


function BrokenTearDown : TTestString;

begin
  Result:='broken teardown';
end;


// Fails when the previous setup had no teardown
function CountingSetup : TTestString;

begin
  Result:='';
  if Setups<>TearDowns then
    Result:='setup without teardown';
  Inc(Setups);
end;


// Fails when there was no matching setup
function CountingTearDown : TTestString;

begin
  Result:='';
  Inc(TearDowns);
  if Setups<>TearDowns then
    Result:='teardown without setup';
end;


// Counts the test in Setups and calls the previous hook
procedure CountingTestStart(aTest : PTest; aSuite : PSuite);

begin
  Inc(Setups);
  PreviousTestStart(aTest,aSuite);
end;


procedure DoCheckHook;

begin
  AssertEquals('Calls of the test start hook',1,Setups);
end;


procedure DoPass;

begin
  AssertPassed;
end;


procedure DoNothing;

begin
end;


procedure DoFailInTheMiddle;

begin
  try
    AssertEquals('Middle',1,2);
    EndReached:=True;
  finally
    FinallyReached:=True;
  end;
end;


procedure DoCheckStopped;

begin
  AssertTrue('Finally block executed',FinallyReached);
  AssertFalse('Code after failure executed',EndReached);
end;


procedure DoCheckContinued;

begin
  AssertTrue('Finally block executed',FinallyReached);
  AssertTrue('Code after failure executed',EndReached);
end;


procedure DoAssertAfterPass;

begin
  AssertPassed;
  AssertTrue('Assertion after pass',False);
end;


procedure DoFailAfterPass;

begin
  AssertPassed;
  FailExit('Failure after pass');
end;


procedure DoRaiseAfterPass;

begin
  AssertPassed;
  raise EConvertError.Create('Exception after pass');
end;


procedure DoIgnoreAfterPass;

begin
  AssertPassed;
  IgnoreExit('Ignore after pass');
end;


procedure DoIgnore;

begin
  IgnoreExit('Not here');
end;


procedure DoFailEmpty;

begin
  FailExit('');
end;


procedure DoFailLong;

begin
  FailExit(TTestString(StringOfChar('x',300))+'END');
end;


procedure DoExpectFail;

begin
  ExpectException('Expect',EFail);
  FailExit('Expected');
end;


procedure DoExpectIgnore;

begin
  ExpectException('Expect',EIgnore);
  IgnoreExit('Expected');
end;


procedure DoFailWhileExpecting;

begin
  ExpectException('Expect',EConvertError);
  AssertTrue('Real failure',False);
end;


procedure DoRaise;

begin
  raise EConvertError.Create('Unexpected');
end;


procedure DoHalt;

begin
  Halt(0);
end;


// Halts with an I/O error pending
procedure DoHaltAfterIOError;

var
  lFile : Text;

begin
  {$I-}
  Assign(lFile,'nosuchdir/nosuchfile');
  Reset(lFile);
  {$I+}
  Halt(0);
end;


procedure DoFailSpecialCharacters;

begin
  FailExit('a'#9'b'#13#10'c\d');
end;


function DoErrorResult : TTestString;

begin
  Result:='Error result';
end;


procedure RaiseConvertError;

begin
  raise EConvertError.Create('Expected');
end;


// Adds aName to WrongResults when aResult differs from aExpected
procedure CheckResult(const aName : String; aExpected,aResult : Boolean);

begin
  if aResult<>aExpected then
    WrongResults:=WrongResults+' '+aName;
end;


// Calls all assertions with values that match if aMatch is True
procedure CallAssertions(aMatch : Boolean);

const
  Second : Array[Boolean] of Byte = (2,1);

var
  lActual : Byte;
  lObject,lOther : TObject;
  lPointer : Pointer;
  lRun : TProcedure;

begin
  lActual:=Second[aMatch];
  CheckResult('True',aMatch,AssertTrue('True',aMatch));
  CheckResult('False',aMatch,AssertFalse('False',not aMatch));
  CheckResult('ShortString',aMatch,AssertEquals('ShortString',ShortString('1'),ShortString(IntToStr(lActual))));
  CheckResult('AnsiString',aMatch,AssertEquals('AnsiString',AnsiString('1'),AnsiString(IntToStr(lActual))));
  CheckResult('UTF8String',aMatch,AssertEquals('UTF8String',UTF8String('1'),UTF8String(IntToStr(lActual))));
  CheckResult('UnicodeString',aMatch,AssertEquals('UnicodeString',UnicodeString('1'),UnicodeString(IntToStr(lActual))));
  CheckResult('Boolean',aMatch,AssertEquals('Boolean',True,aMatch));
  CheckResult('Shortint',aMatch,AssertEquals('Shortint',Shortint(1),Shortint(lActual)));
  CheckResult('Byte',aMatch,AssertEquals('Byte',Byte(1),lActual));
  CheckResult('Smallint',aMatch,AssertEquals('Smallint',Smallint(1),Smallint(lActual)));
  CheckResult('Word',aMatch,AssertEquals('Word',Word(1),Word(lActual)));
  CheckResult('Longint',aMatch,AssertEquals('Longint',Longint(1),Longint(lActual)));
  CheckResult('Cardinal',aMatch,AssertEquals('Cardinal',Cardinal(1),Cardinal(lActual)));
  CheckResult('Int64',aMatch,AssertEquals('Int64',Int64(1),Int64(lActual)));
  CheckResult('QWord',aMatch,AssertEquals('QWord',QWord(1),QWord(lActual)));
  CheckResult('Pointer',aMatch,AssertEquals('Pointer',Pointer(1),Pointer(PtrUInt(lActual))));
  CheckResult('Differs',aMatch,AssertDiffers('Differs',Pointer(2-Ord(aMatch)),Pointer(2)));
  lPointer:=nil;
  if not aMatch then
    lPointer:=@lActual;
  CheckResult('Null',aMatch,AssertNull('Null',lPointer));
  lPointer:=nil;
  if aMatch then
    lPointer:=@lActual;
  CheckResult('NotNull',aMatch,AssertNotNull('NotNull',lPointer));
{$IFNDEF FPUNONE}
  CheckResult('Double',aMatch,AssertEquals('Double',Double(1),Double(lActual)));
  CheckResult('DoubleDelta',aMatch,AssertEquals('DoubleDelta',Double(1.5),Double(lActual)+Ord(not aMatch),Double(0.75)));
  CheckResult('Single',aMatch,AssertEquals('Single',Single(1),Single(lActual)));
{$ENDIF}
  if aMatch then
    begin
    CheckResult('Class',True,AssertEquals('Class',EConvertError,EConvertError));
    CheckResult('Inherits',True,AssertInheritsFrom('Inherits',EConvertError,Exception));
    end
  else
    begin
    CheckResult('Class',False,AssertEquals('Class',EConvertError,EFail));
    CheckResult('ClassExpectedNil',False,AssertEquals('ClassExpectedNil',nil,EFail));
    CheckResult('ClassActualNil',False,AssertEquals('ClassActualNil',EFail,nil));
    CheckResult('Inherits',False,AssertInheritsFrom('Inherits',Exception,EConvertError));
    CheckResult('InheritsNilParent',False,AssertInheritsFrom('InheritsNilParent',EConvertError,TClass(nil)));
    CheckResult('InheritsNilChild',False,AssertInheritsFrom('InheritsNilChild',TClass(nil),EConvertError));
    end;
  lObject:=TObject.Create;
  lOther:=TObject.Create;
  try
    CheckResult('Same',aMatch,AssertSame('Same',lObject,lObject) and aMatch);
    CheckResult('SameOther',False,not aMatch and AssertSame('SameOther',lObject,lOther));
    CheckResult('SameNil',False,not aMatch and AssertSame('SameNil',lObject,nil));
    CheckResult('NotSame',True,AssertNotSame('NotSame',lObject,lOther));
    CheckResult('NotSameEqual',False,not aMatch and AssertNotSame('NotSameEqual',lObject,lObject));
  finally
    lObject.Free;
    lOther.Free;
  end;
  if aMatch then
    lRun:=@RaiseConvertError
  else
    lRun:=@DoNothing;
  CheckResult('Exception',aMatch,AssertException('Exception',EConvertError,lRun));
  if not aMatch then
    CheckResult('OtherException',False,AssertException('OtherException',EFail,TProcedure(@RaiseConvertError)));
end;


procedure DoFailingAssertions;

begin
  CallAssertions(False);
end;


procedure DoPassingAssertions;

begin
  CallAssertions(True);
end;


procedure DoCheckResults;

begin
  AssertEquals('Assertions with a wrong result','',WrongResults);
end;


// Registers the tests of scenario aName and runs them
procedure RunScenario(const aName : String);

begin
  case aName of
    'pass':
      AddTest('Pass',@DoPass,AddSuite('S'));
    'setup':
      begin
      AddTest('Pass',@DoPass,AddSuite('S',@BrokenSetup));
      AddTest('Sub',@DoPass,AddSuite('Child',GetSuite('S')));
      end;
    'teardown':
      AddTest('Pass',@DoPass,AddSuite('S',nil,@BrokenTearDown));
    'pertest':
      begin
      AddSuite('S',@CountingSetup,@CountingTearDown,nil,True);
      AddTest('Pass',@DoPass,'S');
      AddTest('Pass2',@DoPass,'S');
      end;
    'stop',
    'continue':
      begin
      StopOnFailure:=(aName='stop');
      AddTest('Middle',@DoFailInTheMiddle,AddSuite('S'));
      if StopOnFailure then
        AddTest('Check',@DoCheckStopped,'S')
      else
        AddTest('Check',@DoCheckContinued,'S');
      end;
    'afterpass':
      begin
      AddTest('Assert',@DoAssertAfterPass,AddSuite('S'));
      AddTest('Fail',@DoFailAfterPass,'S');
      AddTest('Raise',@DoRaiseAfterPass,'S');
      AddTest('Ignore',@DoIgnoreAfterPass,'S');
      end;
    'empty':
      AddTest('Nothing',@DoNothing,AddSuite('S'));
    'required':
      begin
      RequirePassed:=True;
      AddTest('Nothing',@DoNothing,AddSuite('S'));
      AddTest('Pass',@DoPass,'S');
      AddTest('Expect',@DoExpectFail,'S');
      end;
    'exceptions':
      begin
      StopOnFailure:=True;
      AddTest('Ignore',@DoIgnore,AddSuite('S'));
      AddTest('ExpectFail',@DoExpectFail,'S');
      AddTest('ExpectIgnore',@DoExpectIgnore,'S');
      AddTest('Empty',@DoFailEmpty,'S');
      AddTest('Long',@DoFailLong,'S');
      AddTest('WhileExpecting',@DoFailWhileExpecting,'S');
      AddTest('Raise',@DoRaise,'S');
      end;
    'halt':
      begin
      AddTest('Halt',@DoHalt,AddSuite('S'));
      AddTest('HaltIO',@DoHaltAfterIOError,'S');
      end;
    'assertions':
      begin
      AddTest('Passing',@DoPassingAssertions,AddSuite('S'));
      AddTest('Failing',@DoFailingAssertions,'S');
      AddTest('Check',@DoCheckResults,'S');
      end;
    'inactive':
      begin
      AddTest('ErrorResult',@DoErrorResult,AddSuite('S'));
      Include(AddTest('Inactive',@DoPass,'S')^.Options,toInactive);
      end;
    'nested':
      begin
      AddTest('Special'#9'name',@DoFailSpecialCharacters,AddSuite('Child',AddSuite('S')));
      AddTest('Ignore',@DoIgnore,'S');
      AddTest('Pass',@DoPass,'S');
      Include(AddTest('Inactive',@DoPass,'S')^.Options,toInactive);
      AddTest('Skipped',@DoPass,AddSuite('InactiveSuite',GetSuite('S')));
      Include(GetSuite('S.InactiveSuite')^.Options,soInactive);
      end;
    'hook':
      begin
      PreviousTestStart:=SetTestStartHandler(@CountingTestStart);
      AddTest('Hook',@DoCheckHook,AddSuite('S'));
      end;
    'single':
      begin
      SetTimeHook(@Now);
      RunTest(@DoErrorResult);
      Exit;
      end;
  else
    Halt(99);
  end;
  RunAllSysTests;
end;


{ ---------------------------------------------------------------------
  Tests
  ---------------------------------------------------------------------}

// Runs scenario aName with option aOption, optionally limited to test aTest of suite S.
// Returns the output, and the exit code in aExitCode.
function GetScenarioOutput(const aName,aTest,aOption : String; out aExitCode : Integer) : String;

var
  lFileName : String;
  lLines : TStringList;

begin
  Result:='';
  lFileName:=GetTempFileName;
  lLines:=TStringList.Create;
  try
    if aTest='' then
      aExitCode:=ExecuteProcess(ParamStr(0),[ScenarioOption+aName,aOption,'--output='+lFileName])
    else
      aExitCode:=ExecuteProcess(ParamStr(0),[ScenarioOption+aName,aOption,'--output='+lFileName,'-s','S','-t',aTest]);
    if FileExists(lFileName) then
      begin
      lLines.LoadFromFile(lFileName);
      Result:=lLines.Text;
      end;
  finally
    lLines.Free;
    DeleteFile(lFileName);
  end;
end;


// Runs scenario aName, optionally limited to test aTest of suite S.
// Checks the exit code, and that the output contains all aExpected strings.
procedure CheckScenario(const aName,aTest : String; aExitCode : Integer; const aExpected : array of String);

var
  lOutput,lPrefix : String;
  lExitCode,I : Integer;

begin
  lPrefix:=aName+' '+aTest+': ';
  lOutput:=GetScenarioOutput(aName,aTest,'-n',lExitCode);
  AssertEquals(lPrefix+'exit code',aExitCode,lExitCode);
  for I:=0 to High(aExpected) do
    AssertTrue(lPrefix+'"'+aExpected[I]+'" in output: '+lOutput,Pos(aExpected[I],lOutput)>0);
end;


// Runs scenario aName with the line format, optionally limited to test aTest of suite S.
// Checks the exit code, and that the output has exactly the records in aExpected, with | as field separator.
procedure CheckLines(const aName,aTest : String; aExitCode : Integer; const aExpected : array of String);

var
  lOutput,lExpected,lPrefix : String;
  lExitCode,I : Integer;

begin
  lPrefix:=aName+' '+aTest+' lines: ';
  lOutput:=GetScenarioOutput(aName,aTest,'--format=lines',lExitCode);
  lExpected:='';
  for I:=0 to High(aExpected) do
    lExpected:=lExpected+'#punit|'+aExpected[I]+LineEnding;
  AssertEquals(lPrefix+'exit code',aExitCode,lExitCode);
  AssertEquals(lPrefix+'output',lExpected,StringReplace(lOutput,#9,'|',[rfReplaceAll]));
end;


procedure TestPass;

begin
  CheckScenario('pass','',0,['Test Pass: Passed','Run: 1 Failed: 0']);
  CheckScenario('pass','Pass',0,['Test Pass: Passed']);
  CheckScenario('pass','NoSuchTest',4,[]);
end;


procedure TestSuiteSetupFails;

begin
  CheckScenario('setup','',1,['Suite setup failed : S : broken setup','Suites summary: Run: 1 Failed: 1','Tests summary: Run: 0']);
  CheckScenario('setup','Pass',1,['Suite setup failed : S : broken setup','Tests summary: Run: 0']);
end;


procedure TestSuiteTearDownFails;

begin
  CheckScenario('teardown','',1,['Suite teardown failed : S : broken teardown','Tests summary: Run: 1 Failed: 0']);
  CheckScenario('teardown','Pass',1,['Suite teardown failed : S : broken teardown','Tests summary: Run: 1 Failed: 0']);
end;


procedure TestSetupTearDownPerTest;

begin
  CheckScenario('pertest','',0,['Tests summary: Run: 2 Failed: 0']);
  CheckScenario('pertest','Pass',0,['Tests summary: Run: 1 Failed: 0']);
end;


procedure TestStopOnFailure;

begin
  CheckScenario('stop','',1,['Test Middle: Failed','Test Check: Passed']);
  CheckScenario('continue','',1,['Test Middle: Failed','Test Check: Passed']);
end;


procedure TestAfterPass;

begin
  CheckScenario('afterpass','',1,['Test Assert: Failed (Error message: Assertion after pass)',
                                  'Test Fail: Failed (Error message: Failure after pass)','Test Raise: Failed',
                                  'Failed: 3 Inactive: 0 Ignored: 1']);
end;


procedure TestRequirePassed;

begin
  CheckScenario('empty','',0,['Test Nothing: Passed']);
  CheckScenario('required','',1,['Test Nothing: Failed (Error message: No assertion was made)',
                                 'Test Pass: Passed','Test Expect: Passed','Unimplemented: 1']);
end;


procedure TestExceptions;

begin
  CheckScenario('exceptions','',1,['Test ExpectFail: Passed','Test ExpectIgnore: Passed','Test Empty: Failed',
                                   'xEND','Test WhileExpecting: Failed (Error message: Real failure)',
                                   'Test Raise: Failed','Tests summary: Run: 7 Failed: 4 Inactive: 0 Ignored: 1']);
  CheckScenario('exceptions','Ignore',0,['Failed: 0 Inactive: 0 Ignored: 1']);
end;


procedure TestHalt;

begin
  CheckScenario('halt','',5,['Run aborted in test S.Halt']);
  CheckScenario('halt','HaltIO',5,['Run aborted in test S.HaltIO']);
end;


procedure TestAssertions;

begin
  CheckScenario('assertions','',1,['Test Passing: Passed','Test Failing: Failed','Test Check: Passed']);
end;


procedure TestInactive;

begin
  CheckScenario('inactive','',1,['Test ErrorResult: Failed (Error message: Error result)','Run: 1 Failed: 1 Inactive: 1']);
end;


procedure TestSingle;

begin
  CheckScenario('single','',1,['Error result']);
end;


procedure TestLineFormat;

var
  lExitCode : Integer;

begin
  CheckLines('nested','',1,['run|3','inactive|S/InactiveSuite/Skipped','inactive|S/Inactive',
                            'start|S/Child/Special\tname','fail|S/Child/Special\tname|0|a\tb\r\nc\\d',
                            'start|S/Ignore','ignored|S/Ignore|0|Not here',
                            'start|S/Pass','ok|S/Pass|0','end|3|1|1|0']);
  CheckLines('nested','Pass',0,['run|1','start|S/Pass','ok|S/Pass|0','end|1|0|0|0']);
  CheckLines('nested','Inactive',5,['run|0','inactive|S/Inactive','end|0|1|0|0']);
  CheckLines('setup','',1,['run|2','setupfail|S|broken setup','end|0|0|0|1']);
  CheckLines('teardown','',1,['run|1','start|S/Pass','ok|S/Pass|0','teardownfail|S|broken teardown','end|1|0|0|1']);
  CheckLines('hook','',0,['run|1','start|S/Hook','ok|S/Hook|0','end|1|0|0|0']);
  CheckLines('halt','',5,['run|2','start|S/Halt','abort|S/Halt|5']);
  GetScenarioOutput('pass','','--format=other',lExitCode);
  AssertEquals('Exit code for an unknown format',5,lExitCode);
end;


procedure TestTimeString;

begin
  AssertTrue('5 ms',Pos('0.005',SysTimeString(5))>0);
  AssertTrue('50 ms',Pos('0.050',SysTimeString(50))>0);
  AssertTrue('1500 ms',Pos('1.500',SysTimeString(1500))>0);
end;


begin
  if Pos(ScenarioOption,ParamStr(1))=1 then
    RunScenario(Copy(ParamStr(1),Length(ScenarioOption)+1,MaxInt));
  StopOnFailure:=True;
  RequirePassed:=True;
  AddSuite('PUnit');
  AddTest('Pass',@TestPass,'PUnit');
  AddTest('SuiteSetupFails',@TestSuiteSetupFails,'PUnit');
  AddTest('SuiteTearDownFails',@TestSuiteTearDownFails,'PUnit');
  AddTest('SetupTearDownPerTest',@TestSetupTearDownPerTest,'PUnit');
  AddTest('StopOnFailure',@TestStopOnFailure,'PUnit');
  AddTest('AfterPass',@TestAfterPass,'PUnit');
  AddTest('RequirePassed',@TestRequirePassed,'PUnit');
  AddTest('Exceptions',@TestExceptions,'PUnit');
  AddTest('Halt',@TestHalt,'PUnit');
  AddTest('Assertions',@TestAssertions,'PUnit');
  AddTest('Inactive',@TestInactive,'PUnit');
  AddTest('Single',@TestSingle,'PUnit');
  AddTest('LineFormat',@TestLineFormat,'PUnit');
  AddTest('TimeString',@TestTimeString,'PUnit');
  RunAllSysTests;
end.
