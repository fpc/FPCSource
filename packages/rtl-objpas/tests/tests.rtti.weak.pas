unit tests.rtti.weak;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}

interface

uses
  fpcunit, testregistry, TypInfo, Rtti;

type
  TTestWeakReferences = class(TTestCase)
  published
    // TRttiField.SetValue on a field of a class with the Weak attribute stores the reference uncounted, and the field reads nil once the object is destroyed
    procedure TestSetValueClassField;
    // TRttiField.SetValue on a field of a record with the Weak attribute
    procedure TestSetValueRecordField;
    // TValue.MakeWithoutCopy of a record holding a Weak reference: the value's copy reads nil once the object is destroyed, the source is given up
    procedure TestMakeWithoutCopyRecord;
  end;

implementation

{$RTTI EXPLICIT FIELDS([vcPublic])}

type
  ITestPing = interface
    ['{05C84369-306B-44DC-8284-04A2B51018FB}']
  end;

  TTestPing = class(TInterfacedObject, ITestPing)
  end;

  TWeakHolder = class
  public
    Strong: ITestPing;
    [Weak] Faint: ITestPing;
  end;

  TWeakRecord = record
  public
    Strong: ITestPing;
    [Weak] Faint: ITestPing;
  end;
  PWeakRecord = ^TWeakRecord;

{ sets aName of aInstance to aPing through the field's RTTI; the value's own
  reference is released before this returns }
procedure SetPingField(aType: TRttiType; const aName: string; aInstance: Pointer; aPing: TTestPing);

var
  lPing: ITestPing;
  lValue: TValue;

begin
  lPing:=aPing;
  TValue.Make(@lPing, TypeInfo(ITestPing), lValue);
  aType.GetField(aName).SetValue(aInstance, lValue);
end;


procedure TTestWeakReferences.TestSetValueClassField;

var
  lContext: TRttiContext;
  lType: TRttiType;
  lFirst, lSecond: TTestPing;
  lHolder: TWeakHolder;

begin
  lContext:=TRttiContext.Create;
  lFirst:=TTestPing.Create;
  lFirst._AddRef;
  lSecond:=TTestPing.Create;
  lSecond._AddRef;
  lHolder:=TWeakHolder.Create;
  try
    lType:=lContext.GetType(TWeakHolder);
    SetPingField(lType, 'Faint', lHolder, lFirst);
    SetPingField(lType, 'Faint', lHolder, lSecond);
    AssertEquals('the weak field does not count the object it named before', 1, lFirst.RefCount);
    AssertEquals('the weak field does not count its object', 1, lSecond.RefCount);
    lFirst._Release;
    AssertTrue('the weak field names the second object', Assigned(lHolder.Faint));
    SetPingField(lType, 'Strong', lHolder, lSecond);
    AssertEquals('an ordinary field counts', 2, lSecond.RefCount);
    lHolder.Strong:=nil;
    lSecond._Release;
    AssertFalse('the weak field reads nil once its object is destroyed', Assigned(lHolder.Faint));
  finally
    lHolder.Free;
    lContext.Free;
  end;
end;


procedure TTestWeakReferences.TestSetValueRecordField;

var
  lContext: TRttiContext;
  lType: TRttiType;
  lFirst: TTestPing;
  lRec: TWeakRecord;

begin
  lContext:=TRttiContext.Create;
  try
    lType:=lContext.GetType(TypeInfo(TWeakRecord));
    AssertNotNull('the record field has RTTI', lType.GetField('Faint'));
    lFirst:=TTestPing.Create;
    lFirst._AddRef;
    SetPingField(lType, 'Faint', @lRec, lFirst);
    AssertEquals('the weak field does not count its object', 1, lFirst.RefCount);
    AssertTrue('the weak field names the object', Assigned(lRec.Faint));
    lFirst._Release;
    AssertFalse('the weak field reads nil once its object is destroyed', Assigned(lRec.Faint));
  finally
    lContext.Free;
  end;
end;


procedure TTestWeakReferences.TestMakeWithoutCopyRecord;

const
  cReused = PtrUInt($5A5A5A5A);

var
  lFirst: TTestPing;
  lRec: TWeakRecord;
  lValue: TValue;

begin
  lFirst:=TTestPing.Create;
  lFirst._AddRef;
  lRec.Faint:=lFirst;
  TValue.MakeWithoutCopy(@lRec, TypeInfo(TWeakRecord), lValue);
  { the caller reuses the storage of the record it gave up }
  PPointer(@lRec.Faint)^:=Pointer(cReused);
  AssertEquals('the value does not count the object', 1, lFirst.RefCount);
  AssertTrue('the value names the object', Assigned(PWeakRecord(lValue.GetReferenceToRawData)^.Faint));
  lFirst._Release;
  AssertTrue('the given-up source is not written', PPointer(@lRec.Faint)^=Pointer(cReused));
  AssertFalse('the value reads nil once the object is destroyed', Assigned(PWeakRecord(lValue.GetReferenceToRawData)^.Faint));
  PPointer(@lRec.Faint)^:=nil;
end;

initialization
  RegisterTest(TTestWeakReferences);
end.
