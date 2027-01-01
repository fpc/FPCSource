{ Objective-Pascal classes, protocols and loops with the classes of CocoaAll }
unit UTCObjCClasses;

{$mode objfpc}{$H+}
{$modeswitch objectivec2}

interface

uses
  ctypes, CocoaAll, ObjCController, fpcunit, testregistry;

type
  TTestStringRecord = record
    Str: NSString;
  end;

  TTestController1 = objcclass(NSWindowController, NSWindowDelegateProtocol)
  public
    function init: id; override;
  end;

  { TTestObjCClasses }

  TTestObjCClasses = class(TTestCase)
  private
    FPool: NSAutoreleasePool;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // A for-in loop over an NSMutableArray visits the elements in order, with continue and break.
    procedure TestForIn;
    // Inherited calls return the function result of the parent class.
    procedure TestInheritedResult;
    // A var parameter of an Objective-C method is passed by address.
    procedure TestVarParameter;
    // A record can have a field with an Objective-C class type.
    procedure TestRecordField;
    // Classes in two units can adopt the same protocol, issue #20875.
    procedure TestSharedProtocol;
  end;

implementation

type
  TTestParent = objcclass(NSObject)
    function initTest: id; message 'initTest';
    function testFunction: cint; message 'testFunction';
  end;

  TTestChild = objcclass(TTestParent)
    function initTest: id; message 'initTest'; override;
    function testFunction: cint; message 'testFunction'; override;
  end;

  TTestReceiver = objcclass(NSObject)
    function addressOfVar_length(var aChars: Word; aLength: culong): Pointer; message 'addressOfVar:length:';
    function addressOfPtr_length(aChars: PWord; aLength: culong): Pointer; message 'addressOfPtr:length:';
  end;

var
  ParentInitResult, ChildInitResult: id;
  InheritedResult: cint;


function TTestController1.init: id;

begin
  Result:=inherited init;
end;


function TTestParent.initTest: id;

begin
  Result:=nil;
  Result:=inherited init;
  ParentInitResult:=Result;
end;


function TTestParent.testFunction: cint;

begin
  Result:=1;
end;


function TTestChild.initTest: id;

begin
  Result:=nil;
  Result:=inherited initTest;
  ChildInitResult:=Result;
end;


function TTestChild.testFunction: cint;

begin
  Result:=-1;
  Result:=inherited testFunction;
  InheritedResult:=Result;
  Result:=2;
end;


function TTestReceiver.addressOfVar_length(var aChars: Word; aLength: culong): Pointer;

begin
  Result:=@aChars;
end;


function TTestReceiver.addressOfPtr_length(aChars: PWord; aLength: culong): Pointer;

begin
  Result:=aChars;
end;


procedure TTestObjCClasses.SetUp;

begin
  FPool:=NSAutoreleasePool.alloc.init;
  NSApplication.sharedApplication;
end;


procedure TTestObjCClasses.TearDown;

begin
  FPool.release;
  FPool:=nil;
end;


procedure TTestObjCClasses.TestForIn;

var
  lArray: NSMutableArray;
  lElement: NSString;
  lVisited: AnsiString;
  lCount: Integer;

begin
  lArray:=NSMutableArray.arrayWithObjects(NSSTR('One'),NSSTR('Two'),NSSTR('Three'),NSSTR('Four'),
    NSSTR('Five'),NSSTR('Six'),NSSTR('Seven'),nil);
  lCount:=0;
  lVisited:='';
  for lElement in lArray do
    begin
    Inc(lCount);
    if lCount=2 then
      continue;
    if lCount=5 then
      break;
    lVisited:=lVisited+lElement.UTF8String+' ';
    end;
  AssertEquals('Visited elements','One Three Four ',lVisited);
  AssertEquals('Number of iterations',5,lCount);
end;


procedure TTestObjCClasses.TestInheritedResult;

var
  lParent: TTestParent;
  lChild: TTestChild;

begin
  lParent:=TTestParent(TTestParent.alloc).initTest;
  AssertTrue('Inherited init of the parent returns self',ParentInitResult=id(lParent));
  lChild:=TTestChild(TTestChild.alloc).initTest;
  AssertTrue('Inherited init of the child returns self',ChildInitResult=id(lChild));
  AssertEquals('Result of the parent',1,lParent.testFunction);
  AssertEquals('Result of the child',2,lChild.testFunction);
  AssertEquals('Result of the inherited call',1,InheritedResult);
  lParent.release;
  lChild.release;
end;


procedure TTestObjCClasses.TestVarParameter;

var
  lReceiver: TTestReceiver;
  lChars: array[0..1] of Word;

begin
  lChars[0]:=Ord('c');
  lChars[1]:=0;
  lReceiver:=TTestReceiver(TTestReceiver.alloc).init;
  AssertTrue('Address of the var parameter',lReceiver.addressOfVar_length(lChars[0],1)=Pointer(@lChars[0]));
  AssertTrue('Address of the pointer parameter',lReceiver.addressOfPtr_length(@lChars[0],1)=Pointer(@lChars[0]));
  lReceiver.release;
end;


procedure TTestObjCClasses.TestRecordField;

var
  lRecord: TTestStringRecord;

begin
  lRecord.Str:=NSSTR('One');
  AssertEquals('Length of the string in the record',3,lRecord.Str.length);
end;


procedure TTestObjCClasses.TestSharedProtocol;

var
  lController1: TTestController1;
  lController2: TTestController2;

begin
  lController1:=TTestController1.alloc.init;
  lController2:=TTestController2.alloc.init;
  AssertTrue('Controller in the test unit',lController1.conformsToProtocol_(objcprotocol(NSWindowDelegateProtocol)));
  AssertTrue('Controller in another unit',lController2.conformsToProtocol_(objcprotocol(NSWindowDelegateProtocol)));
  lController1.release;
  lController2.release;
end;


initialization
  RegisterTest(TTestObjCClasses);
end.
