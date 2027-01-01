{ %PUNIT }
{ Tests of the part of punit that the small version also has.
  Failures are checked inside the test, and then removed from its result. }
program testpunitcore;

{$mode objfpc}{$H-}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF};

var
  SuiteSetups, SuiteTearDowns : Integer;
  TestSetups, TestTearDowns : Integer;
  Starts, Completes : Integer;
  Order, InvalidNames : ShortString;
  ProcedureTest : PTest;
  PreviousStart : TTestStartHandler;
  PreviousComplete : TTestCompleteHandler;

{ ---------------------------------------------------------------------
  Hooks, setup and teardown
  ---------------------------------------------------------------------}

// Counts the started tests and calls the previous hook
procedure CountStart(aTest : PTest; aSuite : PSuite);

begin
  Inc(Starts);
  if PreviousStart<>nil then
    PreviousStart(aTest,aSuite);
end;


// Counts the completed tests and calls the previous hook
procedure CountComplete(aTest : PTest; aSuite : PSuite; const aResult : PResultRecord);

begin
  Inc(Completes);
  if PreviousComplete<>nil then
    PreviousComplete(aTest,aSuite,aResult);
end;


function SuiteSetup : TTestString;

begin
  Result:='';
  Inc(SuiteSetups);
end;


function SuiteTearDown : TTestString;

begin
  Result:='';
  Inc(SuiteTearDowns);
end;


function TestSetup : TTestString;

begin
  Result:='';
  Inc(TestSetups);
end;


function TestTearDown : TTestString;

begin
  Result:='';
  Inc(TestTearDowns);
end;


{ ---------------------------------------------------------------------
  Check of a result
  ---------------------------------------------------------------------}

// Detaches the result from the test, so a failure is not counted
procedure StartCheck;

begin
  GetCurrentResult^.Test:=nil;
  GetCurrentResult^.TestResult:=trEmpty;
  GetCurrentResult^.TestMessage:='';
end;


// Compares the result with the expected values and clears it. Fails and returns False when it differs.
function EndCheck(const aName : ShortString; aReturned,aExpectedReturn : Boolean; aResult : TTestResult; const aMessage : ShortString) : Boolean;

var
  lResult : TTestResult;
  lMessage : ShortString;

begin
  lResult:=GetCurrentResult^.TestResult;
  lMessage:=GetCurrentResult^.TestMessage;
  GetCurrentResult^.Test:=GetCurrentTest;
  GetCurrentResult^.TestResult:=trEmpty;
  GetCurrentResult^.TestMessage:='';
  Result:=(aReturned=aExpectedReturn) and (lResult=aResult) and (lMessage=aMessage);
  if not Result then
    Fail(aName+': wrong result, message: '+lMessage);
end;


// Checks a failed assertion
function CheckFailed(const aName : ShortString; aReturned : Boolean; const aMessage : ShortString) : Boolean;

begin
  Result:=EndCheck(aName,aReturned,False,trAssertFailed,aMessage);
  StartCheck;
end;


{ ---------------------------------------------------------------------
  Tests
  ---------------------------------------------------------------------}

function TestPassing : TTestString;

var
  lValue : Byte;

begin
  Result:='';
  lValue:=1;
  if not AssertPassed then exit('AssertPassed');
  if not AssertTrue('True',True) then exit;
  if not AssertFalse('False',False) then exit;
  if not AssertEquals('ShortString',ShortString('a'),ShortString('a')) then exit;
  if not AssertEquals('Boolean',True,lValue=1) then exit;
  if not AssertEquals('Byte',1,lValue) then exit;
  if not AssertEquals('Longint',Longint(-70000),-70000*Longint(lValue)) then exit;
  if not AssertEquals('Int64',Int64(-5000000000),-5000000000*Int64(lValue)) then exit;
  if not AssertEquals('QWord',QWord(1),QWord(lValue)) then exit;
  if not AssertEquals('Pointer',Pointer(@lValue),Pointer(@lValue)) then exit;
  if not AssertDiffers('Differs',nil,@lValue) then exit;
  if not AssertNull('Null',nil) then exit;
  if not AssertNotNull('NotNull',@lValue) then exit;
{$if declared(Double)}
  if not AssertEquals('Double',Double(1.5),Double(lValue)+Double(0.5)) then exit;
  if not AssertEquals('Double delta',Double(1.5),Double(lValue),Double(0.75)) then exit;
  if not AssertEquals('Single',Single(1.5),Single(lValue)+Single(0.5)) then exit;
{$endif}
end;


function TestFailing : TTestString;

begin
  Result:='';
  StartCheck;
  if not CheckFailed('True',AssertTrue('a',False),'a') then exit;
  if not CheckFailed('False',AssertFalse('a',True),'a') then exit;
  if not CheckFailed('ShortString',AssertEquals('a',ShortString('b'),ShortString('c')),'a. Expected: "b" Actual: "c"') then exit;
  if not CheckFailed('Boolean',AssertEquals('a',True,False),'a. Expected: True Actual: False') then exit;
  if not CheckFailed('Longint',AssertEquals('a',Longint(70000),Longint(-70000)),'a. Expected: 70000 Actual: -70000') then exit;
  if not CheckFailed('Int64',AssertEquals('a',Int64(5000000000),Int64(-5000000000)),'a. Expected: 5000000000 Actual: -5000000000') then exit;
  if not CheckFailed('QWord',AssertEquals('a',QWord(1),High(QWord)),'a. Expected: 1 Actual: 18446744073709551615') then exit;
  if not CheckFailed('NotNull',AssertNotNull('a',nil),'a. Expected: Nil Actual: Nil') then exit;
{$if declared(Double)}
  // The message has the value in the notation of Str
  StartCheck;
  if not EndCheck('Double',AssertEquals('a',Double(1.5),Double(1.5),Double(0.1)),True,trEmpty,'') then exit;
  StartCheck;
  if AssertEquals('a',Double(1.5),Double(2.5)) then exit('Double: wrong return value');
  if GetCurrentResult^.TestResult<>trAssertFailed then exit('Double: wrong result');
  StartCheck;
{$endif}
  if not CheckFailed('Fail',Fail('a'),'a') then exit;
  EndCheck('End',False,False,trEmpty,'');
end;


function TestFirstFailure : TTestString;

begin
  Result:='';
  StartCheck;
  AssertPassed;
  Fail('first');
  Fail('second');
  AssertPassed;
  if not EndCheck('First failure',False,False,trAssertFailed,'first') then exit;
  StartCheck;
  if not EndCheck('Ignore',Ignore('reason'),False,trTestIgnore,'reason') then exit;
end;


procedure TestProcedure;

begin
  AssertTrue('Current test',GetCurrentTest=ProcedureTest);
end;


procedure TestChild;

begin
  Order:=Order+'c';
  AssertEquals('Setups of the parent suite',1,SuiteSetups);
  AssertTrue('Current suite',GetCurrentSuite=GetSuite('Child',GetSuite('Parent')));
end;


procedure TestParent;

begin
  Order:=Order+'p';
  AssertEquals('Setups of the suite',1,SuiteSetups);
  AssertEquals('Teardowns of the suite',0,SuiteTearDowns);
end;


procedure TestPerTest;

begin
  AssertEquals('Previous test has a teardown',TestSetups-1,TestTearDowns);
end;


procedure TestOrder;

begin
  if not AssertEquals('Child suites run before the tests',ShortString('cpp'),Order) then exit;
  if not AssertEquals('Setups of the parent suite',1,SuiteSetups) then exit;
  if not AssertEquals('Teardowns of the parent suite',1,SuiteTearDowns) then exit;
  if not AssertEquals('Setups of the tests',2,TestSetups) then exit;
  if not AssertEquals('Teardowns of the tests',2,TestTearDowns) then exit;
  AssertEquals('Completed tests',Starts-1,Completes);
end;


// The registration is done before the run
function TestInvalid : TTestString;

begin
  Result:=InvalidNames;
  AssertPassed;
end;


// Registers a test that the registry has to refuse
procedure AddInvalid(const aName : ShortString; aTest : PTest);

begin
  if aTest<>nil then
    InvalidNames:=InvalidNames+aName+' is accepted. ';
end;


function TestRegistry : TTestString;

begin
  Result:='';
  if not AssertNull('Unknown suite',GetSuite('NoSuchSuite')) then exit;
  if not AssertNotNull('Known suite',GetSuite('Core')) then exit;
  AssertNull('A child suite is not a top-level suite',GetSuite('Child'));
end;


var
  P : PSuite;

begin
  RequirePassed:=True;
  PreviousStart:=SetTestStartHandler(@CountStart);
  PreviousComplete:=SetTestCompleteHandler(@CountComplete);
  AddSuite('Core');
  AddTest('Passing',@TestPassing,'Core');
  AddTest('Failing',@TestFailing,'Core');
  AddTest('FirstFailure',@TestFirstFailure,'Core');
  ProcedureTest:=AddTest('Procedure',@TestProcedure,'Core');
  AddTest('Registry',@TestRegistry,'Core');
  AddTest('Invalid',@TestInvalid,'Core');
  AddInvalid('Test without a suite',AddTest('None',@TestPassing,PSuite(nil)));
  AddInvalid('Test in an unknown suite',AddTest('None',@TestPassing,'NoSuchSuite'));
  AddInvalid('Duplicate test',AddTest('Passing',@TestPassing,'Core'));
  AddInvalid('Test without a name',AddTest('',@TestPassing,'Core'));
  if AddSuite('Core')<>nil then
    InvalidNames:=InvalidNames+'Duplicate suite is accepted. ';
  P:=AddSuite('Parent',@SuiteSetup,@SuiteTearDown);
  AddTest('Parent1',@TestParent,P);
  AddTest('Child',@TestChild,AddSuite('Child',P));
  AddTest('Parent2',@TestParent,P);
  P:=AddSuite('PerTest',@TestSetup,@TestTearDown,nil,True);
  AddTest('First',@TestPerTest,P);
  AddTest('Second',@TestPerTest,P);
  AddTest('Order',@TestOrder,AddSuite('Last'));
  AddTest('Default',@TestPassing);
  RunAllSysTests;
end.
