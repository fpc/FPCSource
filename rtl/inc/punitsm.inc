{
    This file is part of the Free Pascal run time library.
    Small implementation of punit, for targets with little code or data space.
    See the file COPYING.FPC, included in this distribution.
 **********************************************************************}

{$mode objfpc}
{$H-}

interface

Type
  TTestString = ShortString;

Var
  DefaultSuiteName : TTestString = 'Globals'; // Default name to use
  StopOnFailure : Boolean = False; // Has no effect: a failed assertion returns False and the test continues.
  RequirePassed : Boolean = False; // If set to true, a test that makes no assertion fails.
{$if declared(Double)}
  DefaultDoubleDelta : Double = 1E-14;
  DefaultSingleDelta : Single = 1E-9;
{$endif}

Type
  // Test prototypes. Empty result indicates success, nonempty means failure

  // test suite setup.
  TTestSetup = Function : TTestString;
  // test suite teardown.
  TTestTearDown = Function : TTestString;
  // test run.
  TTestRun = Function : TTestString;
  // test run procedure.
  TTestRunProc = Procedure;

  PTest = ^TTest;
  PSuite = ^TSuite;

  // A single test
  TTest = Record
    Run : TTestRun;           // Function to execute when test is run.
    RunProc : TTestRunProc;   // Procedure to execute when test is run. Run takes precedence.
    Name : PShortString;      // Name of the test.
    Data : Pointer;           // Data to be associated with the test.
    Next : PTest;             // Next test in the suite.
  end;

  // A testsuite.
  TSuite = Record
    Suites,                   // First suite inside this suite
    LastSuite,                // Last suite inside this suite
    Next,                     // Next suite at this level
    ParentSuite : PSuite;     // Parent suite of this suite
    Tests,                    // First test in this suite
    LastTest : PTest;         // Last test in this suite
    Setup : TTestSetup;       // Setup function.
    Teardown : TTestTearDown; // Teardown function.
    PerTest : Boolean;        // Run setup and teardown for each test instead of once for the suite.
    Name : PShortString;      // Name of the suite.
    Data : Pointer;           // Data to be associated with the suite.
  end;

  TTestResult = (
    trEmpty,                  // test didn't call any assert or didn't report error.
    trOK,                     // Test ran OK
    trTestIgnore,             // test was ignored
    trAssertFailed            // An assertion failed, or the test returned an error.
  );

  PResultRecord = ^TResultRecord;
  TResultRecord = record
    Suite : PSuite;            // Suite of the test.
    Test : PTest;              // Test from which this is the result.
    TestResult : TTestResult;  // Result.
    TestMessage : TTestString; // Error message, if any.
  end;

  // Handler called at the start of a test run.
  TTestStartHandler = Procedure(ATest : PTest; ASuite : PSuite);
  // Handler called at the end of a test run (regardless of pass/fail);
  TTestCompleteHandler = Procedure(ATest: PTest; ASuite : PSuite; Const TestResult : PResultRecord);

// Register a test suite. Returns Nil if the name is empty or used already, or if there is no memory.
Function AddSuite(Const AName : TTestString; ASetup : TTestSetup = nil; ATearDown : TTestTearDown = Nil; AParent : PSuite = nil; aPerTestSetupTearDown : Boolean = false) : PSuite;
Function AddSuite(Const AName : TTestString; AParent : PSuite) : PSuite;
// Get the suite with the given name in the parent suite, or Nil if there is none.
Function GetSuite(Const AName : TTestString; AParent : PSuite = Nil) : PSuite;
// Register a test in an existing top-level suite. An empty suite name means DefaultSuiteName, this suite is created when needed.
// Returns Nil if there is no suite, if the name of the test is empty or used already, or if there is no memory.
Function AddTest(Const ATestName : TTestString; ARun : TTestRun; Const ASuiteName : TTestString = '') : PTest;
Function AddTest(Const ATestName : TTestString; ARun : TTestRunProc; Const ASuiteName : TTestString = '') : PTest;
// Register a test in a suite.
Function AddTest(Const ATestName : TTestString; ARun : TTestRun; Const ASuite : PSuite) : PTest;
Function AddTest(Const ATestName : TTestString; ARun : TTestRunProc; Const ASuite : PSuite) : PTest;

// Get currently running suite, may be nil.
Function GetCurrentSuite : PSuite;
// Get currently running test, may be nil.
Function GetCurrentTest : PTest;
// Get the result record of the current test.
Function GetCurrentResult : PResultRecord;
// Get a message corresponding to the last error.
Function GetTestErrorMessage : TTestString;

// Mark test as ignored with given message. Always returns false.
Function Ignore(Const Msg : TTestString) : Boolean;
// Mark test as failed with given message. Always returns false.
Function Fail(Const Msg : TTestString) : Boolean;
// Mark test as passed. Counts as an assertion for RequirePassed.
Function AssertPassed(Const AMessage : TTestString = '') : Boolean;
// Mark test as failed if ACondition is false. Returns ACondition
Function AssertTrue(Const AMessage : TTestString; ACondition : Boolean) : Boolean;
// Mark test as failed if ACondition is true. Returns Not ACondition
Function AssertFalse(Const AMessage : TTestString; ACondition : Boolean) : Boolean;
// Check if 2 strings are equal. Mark test as failed if not.
Function AssertEquals(Const AMessage : TTestString; Const AExpected, AActual : ShortString) : Boolean;
{$ifdef FPC_HAS_FEATURE_ANSISTRINGS}
Function AssertEquals(Const AMessage : TTestString; Const AExpected, AActual : AnsiString) : Boolean;
{$endif FPC_HAS_FEATURE_ANSISTRINGS}
// Check if 2 ordinals are equal. Mark test as failed if not.
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Boolean) : Boolean;
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Longint) : Boolean;
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Int64) : Boolean;
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : QWord) : Boolean;
{$if declared(Double)}
// Check if the difference of 2 floating point values is less than ADelta. Mark test as failed if not.
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Double; ADelta : Double = 0) : Boolean;
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Single; ADelta : Single = 0) : Boolean;
{$endif}
// Check if 2 pointers are equal. Mark test as failed if not.
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Pointer) : Boolean;
// Check if 2 pointers are different. Mark test as failed if not.
Function AssertDiffers(Const AMessage : TTestString; AExpected, AActual : Pointer) : Boolean;
// Check if a pointer is nil. Mark test as failed if not.
Function AssertNull(Const AMessage : TTestString; AValue : Pointer) : Boolean;
// Check if a pointer is not nil. Mark test as failed if it is.
Function AssertNotNull(Const AMessage : TTestString; AValue : Pointer) : Boolean;

// Set the test hooks. The old value is returned, so hooks can be chained.
Function SetTestStartHandler(AHandler : TTestStartHandler) : TTestStartHandler;
Function SetTestCompleteHandler(AHandler : TTestCompleteHandler) : TTestCompleteHandler;

// Run all tests and write the results in the line format of punit. The command line is not used.
// Program exit codes:
// 0 : All tests completed succesfully
// 1 : tests completed with failures, or a suite setup/teardown failed.
// 5 : There are no suites, or a test halted the program.
Procedure RunAllSysTests;
// Get test setting. There is no settings file, the result is always empty.
Function SysGetSetting(Const AName : TTestString) : TTestString;

implementation

Type
  TNumberString = String[24];

Var
  Root : TSuite;
  CurrentSuite : PSuite;
  CurrentTest : PTest;
  CurrentResult : TResultRecord;
  HaveAssert : Boolean;
  TestStartHandler : TTestStartHandler;
  TestCompleteHandler : TTestCompleteHandler;
  TestsRun,
  TestsFailed,
  TestsIgnored,
  SuitesFailed : Integer;

{ ---------------------------------------------------------------------
  Registration
  ---------------------------------------------------------------------}

// Allocate zeroed memory
Function NewMem(ASize : SizeInt) : Pointer;

begin
  GetMem(Result,ASize);
  if Result<>Nil then
    FillChar(Result^,ASize,0);
end;


// Allocate a copy of a name
Function NewName(Const AName : TTestString) : PShortString;

begin
  Result:=NewMem(Length(AName)+1);
  if Result<>Nil then
    Move(AName[0],Result^[0],Length(AName)+1);
end;


Function AddSuite(Const AName : TTestString; ASetup : TTestSetup; ATearDown : TTestTearDown; AParent : PSuite; aPerTestSetupTearDown : Boolean) : PSuite;

begin
  Result:=Nil;
  if (AName='') or (GetSuite(AName,AParent)<>Nil) then
    exit;
  Result:=NewMem(SizeOf(TSuite));
  if Result=Nil then
    exit;
  Result^.Name:=NewName(AName);
  if Result^.Name=Nil then
    exit(Nil);
  Result^.Setup:=ASetup;
  Result^.Teardown:=ATearDown;
  Result^.PerTest:=aPerTestSetupTearDown;
  Result^.ParentSuite:=AParent;
  if AParent=Nil then
    AParent:=@Root;
  if AParent^.Suites=Nil then
    AParent^.Suites:=Result
  else
    AParent^.LastSuite^.Next:=Result;
  AParent^.LastSuite:=Result;
end;


Function AddSuite(Const AName : TTestString; AParent : PSuite) : PSuite;

begin
  Result:=AddSuite(AName,TTestSetup(Nil),TTestTearDown(Nil),AParent,False);
end;


Function GetSuite(Const AName : TTestString; AParent : PSuite) : PSuite;

begin
  if AParent=Nil then
    AParent:=@Root;
  Result:=AParent^.Suites;
  While (Result<>Nil) and (Result^.Name^<>AName) do
    Result:=Result^.Next;
end;


// Get a top-level suite. Creates the default suite when needed.
Function FindSuite(Const AName : TTestString) : PSuite;

begin
  if AName<>'' then
    exit(GetSuite(AName));
  Result:=GetSuite(DefaultSuiteName);
  if Result=Nil then
    Result:=AddSuite(DefaultSuiteName,PSuite(Nil));
end;


// Add a test without a function to a suite
Function DoAddTest(Const ATestName : TTestString; ASuite : PSuite) : PTest;

Var
  T : PTest;

begin
  Result:=Nil;
  if (ASuite=Nil) or (ATestName='') then
    exit;
  T:=ASuite^.Tests;
  While T<>Nil do
    begin
    if T^.Name^=ATestName then
      exit;
    T:=T^.Next;
    end;
  Result:=NewMem(SizeOf(TTest));
  if Result=Nil then
    exit;
  Result^.Name:=NewName(ATestName);
  if Result^.Name=Nil then
    exit(Nil);
  if ASuite^.Tests=Nil then
    ASuite^.Tests:=Result
  else
    ASuite^.LastTest^.Next:=Result;
  ASuite^.LastTest:=Result;
end;


Function AddTest(Const ATestName : TTestString; ARun : TTestRun; Const ASuite : PSuite) : PTest;

begin
  Result:=DoAddTest(ATestName,ASuite);
  if Result<>Nil then
    Result^.Run:=ARun;
end;


Function AddTest(Const ATestName : TTestString; ARun : TTestRunProc; Const ASuite : PSuite) : PTest;

begin
  Result:=DoAddTest(ATestName,ASuite);
  if Result<>Nil then
    Result^.RunProc:=ARun;
end;


Function AddTest(Const ATestName : TTestString; ARun : TTestRun; Const ASuiteName : TTestString) : PTest;

begin
  Result:=AddTest(ATestName,ARun,FindSuite(ASuiteName));
end;


Function AddTest(Const ATestName : TTestString; ARun : TTestRunProc; Const ASuiteName : TTestString) : PTest;

begin
  Result:=AddTest(ATestName,ARun,FindSuite(ASuiteName));
end;


{ ---------------------------------------------------------------------
  State
  ---------------------------------------------------------------------}

Function GetCurrentSuite : PSuite;

begin
  Result:=CurrentSuite;
end;


Function GetCurrentTest : PTest;

begin
  Result:=CurrentTest;
end;


Function GetCurrentResult : PResultRecord;

begin
  Result:=@CurrentResult;
end;


Function GetTestErrorMessage : TTestString;

begin
  Result:='No suite, empty or duplicate name, or not enough memory';
end;


Function SetTestStartHandler(AHandler : TTestStartHandler) : TTestStartHandler;

begin
  Result:=TestStartHandler;
  TestStartHandler:=AHandler;
end;


Function SetTestCompleteHandler(AHandler : TTestCompleteHandler) : TTestCompleteHandler;

begin
  Result:=TestCompleteHandler;
  TestCompleteHandler:=AHandler;
end;


Function SysGetSetting(Const AName : TTestString) : TTestString;

begin
  Result:='';
end;


{ ---------------------------------------------------------------------
  Assertions
  ---------------------------------------------------------------------}

// Set the result of the current test. The first failure or ignore is kept.
Procedure SetTestResult(AResult : TTestResult; Const AMessage : TTestString);

begin
  if CurrentResult.TestResult>trOK then
    exit;
  CurrentResult.TestResult:=AResult;
  CurrentResult.TestMessage:=AMessage;
end;


Function Ignore(Const Msg : TTestString) : Boolean;

begin
  SetTestResult(trTestIgnore,Msg);
  Result:=False;
end;


Function Fail(Const Msg : TTestString) : Boolean;

begin
  HaveAssert:=True;
  SetTestResult(trAssertFailed,Msg);
  Result:=False;
end;


Function AssertPassed(Const AMessage : TTestString) : Boolean;

begin
  HaveAssert:=True;
  SetTestResult(trOK,AMessage);
  Result:=True;
end;


Function AssertTrue(Const AMessage : TTestString; ACondition : Boolean) : Boolean;

begin
  HaveAssert:=True;
  if not ACondition then
    Fail(AMessage);
  Result:=ACondition;
end;


Function AssertFalse(Const AMessage : TTestString; ACondition : Boolean) : Boolean;

begin
  Result:=AssertTrue(AMessage,not ACondition);
end;


// Mark test as failed with the expected and actual value
Function FailValues(Const AMessage,AExpected,AActual : TTestString) : Boolean;

begin
  Result:=Fail(AMessage+'. Expected: '+AExpected+' Actual: '+AActual);
end;


Function AssertEquals(Const AMessage : TTestString; Const AExpected, AActual : ShortString) : Boolean;

begin
  if AExpected=AActual then
    Result:=AssertTrue('',True)
  else
    Result:=FailValues(AMessage,'"'+AExpected+'"','"'+AActual+'"');
end;


{$ifdef FPC_HAS_FEATURE_ANSISTRINGS}
Function AssertEquals(Const AMessage : TTestString; Const AExpected, AActual : AnsiString) : Boolean;

begin
  if AExpected=AActual then
    Result:=AssertTrue('',True)
  else
    Result:=FailValues(AMessage,'"'+ShortString(AExpected)+'"','"'+ShortString(AActual)+'"');
end;
{$endif FPC_HAS_FEATURE_ANSISTRINGS}


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Boolean) : Boolean;

Const
  BStrs : Array[Boolean] of String[5] = ('False','True');

begin
  if AExpected=AActual then
    Result:=AssertTrue('',True)
  else
    Result:=FailValues(AMessage,BStrs[AExpected],BStrs[AActual]);
end;


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Longint) : Boolean;

Var
  SE,SA : TNumberString;

begin
  if AExpected=AActual then
    exit(AssertTrue('',True));
  Str(AExpected,SE);
  Str(AActual,SA);
  Result:=FailValues(AMessage,SE,SA);
end;


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Int64) : Boolean;

Var
  SE,SA : TNumberString;

begin
  if AExpected=AActual then
    exit(AssertTrue('',True));
  Str(AExpected,SE);
  Str(AActual,SA);
  Result:=FailValues(AMessage,SE,SA);
end;


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : QWord) : Boolean;

Var
  SE,SA : TNumberString;

begin
  if AExpected=AActual then
    exit(AssertTrue('',True));
  Str(AExpected,SE);
  Str(AActual,SA);
  Result:=FailValues(AMessage,SE,SA);
end;


{$if declared(Double)}
Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Double; ADelta : Double) : Boolean;

Var
  SE,SA : TNumberString;

begin
  if ADelta=0 then
    ADelta:=DefaultDoubleDelta;
  if Abs(AExpected-AActual)<ADelta then
    exit(AssertTrue('',True));
  Str(AExpected,SE);
  Str(AActual,SA);
  Result:=FailValues(AMessage,SE,SA);
end;


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Single; ADelta : Single) : Boolean;

Var
  SE,SA : TNumberString;

begin
  if ADelta=0 then
    ADelta:=DefaultSingleDelta;
  if Abs(AExpected-AActual)<ADelta then
    exit(AssertTrue('',True));
  Str(AExpected,SE);
  Str(AActual,SA);
  Result:=FailValues(AMessage,SE,SA);
end;
{$endif}


// Text of a pointer
Function PointerToStr(P : Pointer) : TNumberString;

begin
  if P=Nil then
    Result:='Nil'
  else
    Result:=HexStr(P);
end;


Function AssertEquals(Const AMessage : TTestString; AExpected, AActual : Pointer) : Boolean;

begin
  if AExpected=AActual then
    Result:=AssertTrue('',True)
  else
    Result:=FailValues(AMessage,PointerToStr(AExpected),PointerToStr(AActual));
end;


Function AssertDiffers(Const AMessage : TTestString; AExpected, AActual : Pointer) : Boolean;

begin
  if AExpected<>AActual then
    Result:=AssertTrue('',True)
  else
    Result:=FailValues(AMessage,PointerToStr(AExpected),PointerToStr(AActual));
end;


Function AssertNull(Const AMessage : TTestString; AValue : Pointer) : Boolean;

begin
  Result:=AssertEquals(AMessage,Pointer(Nil),AValue);
end;


Function AssertNotNull(Const AMessage : TTestString; AValue : Pointer) : Boolean;

begin
  Result:=AssertDiffers(AMessage,Nil,AValue);
end;


{ ---------------------------------------------------------------------
  Output, in the line format of punit
  ---------------------------------------------------------------------}

// Write S, escaping the characters that separate fields and records
Procedure WriteEscaped(Const S : TTestString);

Var
  I : Integer;

begin
  For I:=1 to Length(S) do
    Case S[I] of
      #9 : Write('\t');
      #10 : Write('\n');
      #13 : Write('\r');
      '\' : Write('\\');
    else
      Write(S[I]);
    end;
end;


// Write the name of a suite, preceded by its parent suites
Procedure WriteSuiteName(ASuite : PSuite);

begin
  if ASuite^.ParentSuite<>Nil then
    begin
    WriteSuiteName(ASuite^.ParentSuite);
    Write('/');
    end;
  WriteEscaped(ASuite^.Name^);
end;


// Write the marker, the record type and the name of the suite, leaving the line open
Procedure LineStart(Const ARecord : TNumberString; ASuite : PSuite);

begin
  Write('#punit'#9,ARecord,#9);
  WriteSuiteName(ASuite);
end;


// Write the marker, the record type and the name of the current test, leaving the line open
Procedure LineTest(Const ARecord : TNumberString);

begin
  LineStart(ARecord,CurrentSuite);
  Write('/');
  WriteEscaped(CurrentTest^.Name^);
end;


// End the line and write it out
Procedure LineEnd;

begin
  Writeln;
  Flush(Output);
end;


// Count a failed suite setup or teardown and write its record
Procedure SuiteError(Const ARecord : TNumberString; ASuite : PSuite; Const AError : TTestString);

begin
  Inc(SuitesFailed);
  LineStart(ARecord,ASuite);
  Write(#9);
  WriteEscaped(AError);
  LineEnd;
end;


{ ---------------------------------------------------------------------
  Running tests
  ---------------------------------------------------------------------}

// Run the setup of a suite. Returns False if it failed.
Function RunSetup(ASuite : PSuite) : Boolean;

Var
  S : TTestString;

begin
  Result:=True;
  if ASuite^.Setup=Nil then
    exit;
  S:=ASuite^.Setup();
  Result:=S='';
  if not Result then
    begin
    SetTestResult(trAssertFailed,S);
    SuiteError('setupfail',ASuite,S);
    end;
end;


// Run the teardown of a suite
Procedure RunTearDown(ASuite : PSuite);

Var
  S : TTestString;

begin
  if ASuite^.Teardown=Nil then
    exit;
  S:=ASuite^.Teardown();
  if S<>'' then
    begin
    SetTestResult(trAssertFailed,S);
    SuiteError('teardownfail',ASuite,S);
    end;
end;


// Call the function or procedure of the current test
Procedure CallTest;

Var
  S : TTestString;

begin
  S:='';
  if CurrentTest^.Run<>Nil then
    S:=CurrentTest^.Run()
  else if CurrentTest^.RunProc<>Nil then
    CurrentTest^.RunProc()
  else
    S:='No test procedure';
  // Read IOResult so it is reset.
  if IOResult<>0 then;
  if S<>'' then
    Fail(S)
  else if RequirePassed and not HaveAssert then
    SetTestResult(trAssertFailed,'No assertion was made')
  else
    SetTestResult(trOK,'');
end;


// Run a test of the current suite
Procedure RunSingleTest(ATest : PTest);

Const
  Records : Array[TTestResult] of String[7] = ('empty','ok','ignored','fail');

begin
  CurrentTest:=ATest;
  CurrentResult.Suite:=CurrentSuite;
  CurrentResult.Test:=ATest;
  CurrentResult.TestResult:=trEmpty;
  CurrentResult.TestMessage:='';
  HaveAssert:=False;
  LineTest('start');
  LineEnd;
  if TestStartHandler<>Nil then
    TestStartHandler(ATest,CurrentSuite);
  if not CurrentSuite^.PerTest or RunSetup(CurrentSuite) then
    begin
    CallTest;
    Inc(TestsRun);
    if CurrentSuite^.PerTest then
      RunTearDown(CurrentSuite);
    end;
  if TestCompleteHandler<>Nil then
    TestCompleteHandler(ATest,CurrentSuite,@CurrentResult);
  LineTest(Records[CurrentResult.TestResult]);
  Write(#9'0');
  if CurrentResult.TestResult>trOK then
    begin
    Write(#9);
    WriteEscaped(CurrentResult.TestMessage);
    end;
  LineEnd;
  if CurrentResult.TestResult=trAssertFailed then
    Inc(TestsFailed)
  else if CurrentResult.TestResult=trTestIgnore then
    Inc(TestsIgnored);
  CurrentTest:=Nil;
end;


// Run the suites inside a suite, and then its tests
Procedure RunSingleSuite(ASuite : PSuite);

Var
  S : PSuite;
  T : PTest;

begin
  if not ASuite^.PerTest and not RunSetup(ASuite) then
    exit;
  S:=ASuite^.Suites;
  While S<>Nil do
    begin
    RunSingleSuite(S);
    S:=S^.Next;
    end;
  CurrentSuite:=ASuite;
  T:=ASuite^.Tests;
  While T<>Nil do
    begin
    RunSingleTest(T);
    T:=T^.Next;
    end;
  if not ASuite^.PerTest then
    RunTearDown(ASuite);
  CurrentSuite:=Nil;
end;


// Number of tests in a suite and its sub suites
Function CountTests(ASuite : PSuite) : Integer;

Var
  S : PSuite;
  T : PTest;

begin
  Result:=0;
  S:=ASuite^.Suites;
  While S<>Nil do
    begin
    Inc(Result,CountTests(S));
    S:=S^.Next;
    end;
  T:=ASuite^.Tests;
  While T<>Nil do
    begin
    Inc(Result);
    T:=T^.Next;
    end;
end;


Procedure RunAllSysTests;

begin
  Write('#punit'#9'run'#9,CountTests(@Root));
  LineEnd;
  RunSingleSuite(@Root);
  Write('#punit'#9'end'#9,TestsRun,#9,TestsFailed,#9,TestsIgnored,#9,SuitesFailed);
  LineEnd;
  if Root.Suites=Nil then
    Halt(5);
  if (TestsFailed<>0) or (SuitesFailed<>0) then
    Halt(1);
end;


finalization
  if CurrentTest<>Nil then
    begin
    // Clear pending I/O error.
    if IOResult<>0 then;
    if ExitCode=0 then
      ExitCode:=5;
    LineTest('abort');
    Write(#9,ExitCode);
    LineEnd;
    end;
