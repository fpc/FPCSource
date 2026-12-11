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
    // TRttiField.GetValue on a field of a class with the Weak attribute gives the interface it names, or nil once the object is destroyed
    procedure TestGetValueClassField;
    // TRttiField.GetValue on a field of a record with the Weak attribute
    procedure TestGetValueRecordField;
    // GetInterfaceProp and SetInterfaceProp on a published property over a field with the Weak attribute
    procedure TestInterfacePropField;
    // TRttiProperty.SetValue and GetValue on a published property over a field with the Weak attribute
    procedure TestRttiPropertyField;
    // SetRawInterfaceProp and GetRawInterfaceProp on a published property over a field with the Weak attribute
    procedure TestRawInterfacePropField;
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

  {$M+}
  TWeakPublished = class
  private
    [Weak] FFaint: ITestPing;
  published
    property Faint: ITestPing read FFaint write FFaint;
  end;
  {$M-}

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


{ whether aField of aInstance read through its RTTI names aObj; the value's
  own reference is released before this returns }
function FieldNames(aField: TRttiField; aInstance: Pointer; aObj: TObject): Boolean;

begin
  Result:=(aField.GetValue(aInstance).AsInterface as TObject)=aObj;
end;


{ sets the Faint property of aInstance to aPing through SetInterfaceProp }
procedure SetPingProp(aInstance: TObject; aPing: TTestPing);

var
  lPing: ITestPing;

begin
  lPing:=aPing;
  SetInterfaceProp(aInstance, 'Faint', lPing);
end;


{ whether the Faint property of aInstance read through GetInterfaceProp names
  aObj; the read reference is released before this returns }
function PropNames(aInstance: TObject; aObj: TObject): Boolean;

begin
  Result:=(GetInterfaceProp(aInstance, 'Faint') as TObject)=aObj;
end;


procedure TTestWeakReferences.TestGetValueClassField;

var
  lContext: TRttiContext;
  lField: TRttiField;
  lFirst: TTestPing;
  lHolder: TWeakHolder;

begin
  lContext:=TRttiContext.Create;
  lFirst:=TTestPing.Create;
  lFirst._AddRef;
  lHolder:=TWeakHolder.Create;
  try
    lField:=lContext.GetType(TWeakHolder).GetField('Faint');
    AssertTrue('an unassigned weak field gives nil', FieldNames(lField, lHolder, nil));
    lHolder.Faint:=lFirst;
    AssertTrue('the value names the object', FieldNames(lField, lHolder, lFirst));
    AssertEquals('the weak field does not count', 1, lFirst.RefCount);
    lFirst._Release;
    AssertTrue('the value is nil once the object is destroyed', FieldNames(lField, lHolder, nil));
  finally
    lHolder.Free;
    lContext.Free;
  end;
end;


procedure TTestWeakReferences.TestGetValueRecordField;

var
  lContext: TRttiContext;
  lField: TRttiField;
  lFirst: TTestPing;
  lRec: TWeakRecord;

begin
  lContext:=TRttiContext.Create;
  try
    lField:=lContext.GetType(TypeInfo(TWeakRecord)).GetField('Faint');
    lFirst:=TTestPing.Create;
    lFirst._AddRef;
    lRec.Faint:=lFirst;
    AssertTrue('the value names the object', FieldNames(lField, @lRec, lFirst));
    AssertEquals('the weak field does not count', 1, lFirst.RefCount);
    lFirst._Release;
    AssertTrue('the value is nil once the object is destroyed', FieldNames(lField, @lRec, nil));
  finally
    lContext.Free;
  end;
end;


procedure TTestWeakReferences.TestInterfacePropField;

var
  lFirst: TTestPing;
  lHolder: TWeakPublished;

begin
  lFirst:=TTestPing.Create;
  lFirst._AddRef;
  lHolder:=TWeakPublished.Create;
  try
    SetPingProp(lHolder, lFirst);
    AssertEquals('the property does not count', 1, lFirst.RefCount);
    AssertTrue('the property names the object', PropNames(lHolder, lFirst));
    AssertEquals('the read value is released', 1, lFirst.RefCount);
    lFirst._Release;
    AssertTrue('the property reads nil once the object is destroyed', PropNames(lHolder, nil));
  finally
    lHolder.Free;
  end;
end;


{ sets the Faint property of aInstance to aPing through TRttiProperty.SetValue }
procedure SetPingRttiProp(aProp: TRttiProperty; aInstance: TObject; aPing: TTestPing);

var
  lPing: ITestPing;
  lValue: TValue;

begin
  lPing:=aPing;
  TValue.Make(@lPing, TypeInfo(ITestPing), lValue);
  aProp.SetValue(aInstance, lValue);
end;


{ whether the Faint property of aInstance read through TRttiProperty.GetValue
  names aObj; the read reference is released before this returns }
function RttiPropNames(aProp: TRttiProperty; aInstance: TObject; aObj: TObject): Boolean;

begin
  Result:=(aProp.GetValue(aInstance).AsInterface as TObject)=aObj;
end;


procedure TTestWeakReferences.TestRttiPropertyField;

var
  lContext: TRttiContext;
  lProp: TRttiProperty;
  lFirst, lSecond: TTestPing;
  lHolder: TWeakPublished;

begin
  lContext:=TRttiContext.Create;
  lFirst:=TTestPing.Create;
  lFirst._AddRef;
  lSecond:=TTestPing.Create;
  lSecond._AddRef;
  lHolder:=TWeakPublished.Create;
  try
    lProp:=lContext.GetType(TWeakPublished).GetProperty('Faint');
    AssertNotNull('the property has RTTI', lProp);
    AssertTrue('an unassigned weak property gives nil', RttiPropNames(lProp, lHolder, nil));
    SetPingRttiProp(lProp, lHolder, lFirst);
    AssertEquals('the property does not count', 1, lFirst.RefCount);
    AssertTrue('the property names the object', RttiPropNames(lProp, lHolder, lFirst));
    AssertEquals('the read value is released', 1, lFirst.RefCount);
    SetPingRttiProp(lProp, lHolder, lSecond);
    AssertEquals('the property does not count the object it named before', 1, lFirst.RefCount);
    AssertEquals('the property does not count its new object', 1, lSecond.RefCount);
    lFirst._Release;
    AssertTrue('the property names the second object', RttiPropNames(lProp, lHolder, lSecond));
    lSecond._Release;
    AssertTrue('the property reads nil once the object is destroyed', RttiPropNames(lProp, lHolder, nil));
  finally
    lHolder.Free;
    lContext.Free;
  end;
end;


procedure TTestWeakReferences.TestRawInterfacePropField;

var
  lFirst, lSecond: TTestPing;
  lFirstPing, lSecondPing: ITestPing;
  lFirstRaw, lSecondRaw: Pointer;
  lHolder: TWeakPublished;

begin
  lFirst:=TTestPing.Create;
  lFirstPing:=lFirst;
  lFirstRaw:=Pointer(lFirstPing);
  lSecond:=TTestPing.Create;
  lSecondPing:=lSecond;
  lSecondRaw:=Pointer(lSecondPing);
  lHolder:=TWeakPublished.Create;
  try
    AssertTrue('an unassigned weak property gives nil', GetRawInterfaceProp(lHolder, 'Faint')=nil);
    SetRawInterfaceProp(lHolder, 'Faint', lFirstRaw);
    AssertEquals('the property does not count', 1, lFirst.RefCount);
    AssertTrue('the raw value is the interface pointer stored', GetRawInterfaceProp(lHolder, 'Faint')=lFirstRaw);
    AssertTrue('the field names the object', Pointer(lHolder.FFaint)=lFirstRaw);
    SetRawInterfaceProp(lHolder, 'Faint', lSecondRaw);
    AssertEquals('the property does not count the object it named before', 1, lFirst.RefCount);
    AssertEquals('the property does not count its new object', 1, lSecond.RefCount);
    lFirstPing:=nil;
    AssertTrue('the property names the second object', GetRawInterfaceProp(lHolder, 'Faint')=lSecondRaw);
    lSecondPing:=nil;
    AssertTrue('the property reads nil once the object is destroyed', GetRawInterfaceProp(lHolder, 'Faint')=nil);
    AssertTrue('the field reads nil once the object is destroyed', lHolder.FFaint=nil);
  finally
    lHolder.Free;
  end;
end;


initialization
  RegisterTest(TTestWeakReferences);
end.
