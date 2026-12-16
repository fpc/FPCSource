unit tests.rtti.parent;

{ TRttiObject.Parent: the declaring type of members, the method, invokable type or indexed property of parameters }

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  fpcunit, testregistry, Classes, SysUtils, TypInfo, Rtti;

{$RTTI EXPLICIT
  FIELDS([vcPublic])
  PROPERTIES([vcPublic,vcPublished])
  METHODS([vcPublic,vcPublished])}

type
  TParentTestClass = class
  private
    function GetItem(aIndex: Integer): Integer;
  public
    FValue: Integer;
    procedure Run(aValue: Integer; const aText: string);
    property Value: Integer read FValue;
    property Items[aIndex: Integer]: Integer read GetItem;
  end;

  TParentTestRecord = record
  public
    procedure Run(aValue: Integer);
  end;

  {$INTERFACES COM}
  {$M+}
  IParentTest = interface
    ['{3D8F2A64-5B9C-4E1A-9F27-6C0B8D4E2A17}']
    procedure Run(aValue: Integer);
  end;
  {$M-}

  TParentTestProc = procedure(aValue: Integer; aOther: Integer);
  TParentTestMethod = procedure(aValue: Integer) of object;

  { TTestRttiParent }

  TTestRttiParent = class(TTestCase)
  private
    FCtx: TRttiContext;
    procedure CheckParameterParents(const aWhat: String; aOwner: TRttiObject; const aParams: TRttiParameterArray;
      aCount: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTypeHasNoParent;
    procedure TestMemberParentIsDeclaringType;
    procedure TestClassMethodParameterParent;
    procedure TestIndexedPropertyParameterParent;
    procedure TestRecordMethodParameterParent;
    procedure TestInterfaceMethodParameterParent;
    procedure TestProcedureTypeParameterParent;
    procedure TestMethodTypeParameterParent;
    procedure TestParentSameAfterSecondLookup;
  end;

implementation

{ TParentTestClass }

function TParentTestClass.GetItem(aIndex: Integer): Integer;

begin
  Result:=aIndex;
end;


procedure TParentTestClass.Run(aValue: Integer; const aText: string);

begin
end;


{ TParentTestRecord }

procedure TParentTestRecord.Run(aValue: Integer);

begin
end;


{ TTestRttiParent }

procedure TTestRttiParent.SetUp;

begin
  FCtx:=TRttiContext.Create;
  FCtx.UsePublishedOnly:=False;
end;


procedure TTestRttiParent.TearDown;

begin
  FCtx.Free;
end;


procedure TTestRttiParent.CheckParameterParents(const aWhat: String; aOwner: TRttiObject;
  const aParams: TRttiParameterArray; aCount: Integer);

var
  lIndex: Integer;

begin
  AssertEquals(aWhat+': parameter count',aCount,Length(aParams));
  for lIndex:=0 to High(aParams) do
    AssertSame(aWhat+': Parent of parameter '+aParams[lIndex].Name,aOwner,aParams[lIndex].Parent);
end;


procedure TTestRttiParent.TestTypeHasNoParent;

begin
  AssertNull('A class type has no Parent',FCtx.GetType(TParentTestClass).Parent);
  AssertNull('Integer has no Parent',FCtx.GetType(TypeInfo(Integer)).Parent);
end;


procedure TTestRttiParent.TestMemberParentIsDeclaringType;

var
  lType: TRttiType;
  lDeclaring: TRttiType;

begin
  lType:=FCtx.GetType(TParentTestClass);
  lDeclaring:=lType.GetMethod('Run').Parent;
  AssertSame('Parent of a method is the declaring type',lType,lDeclaring);
  AssertSame('Parent of a field is the declaring type',lType,lType.GetField('FValue').Parent);
  AssertSame('Parent of a property is the declaring type',lType,lType.GetProperty('Value').Parent);
  AssertSame('Parent of an indexed property is the declaring type',lType,lType.GetIndexedProperty('Items').Parent);
  AssertSame('TRttiObject(member).Parent gives the same object',TRttiObject(lType),TRttiObject(lType.GetMethod('Run')).Parent);
end;


procedure TTestRttiParent.TestClassMethodParameterParent;

var
  lMethod: TRttiMethod;

begin
  lMethod:=FCtx.GetType(TParentTestClass).GetMethod('Run');
  CheckParameterParents('class method',lMethod,lMethod.GetParameters,2);
  AssertEquals('The parameter leads back to the method name','Run',(lMethod.GetParameters[0].Parent as TRttiMethod).Name);
end;


procedure TTestRttiParent.TestIndexedPropertyParameterParent;

var
  lProperty: TRttiIndexedProperty;

begin
  lProperty:=FCtx.GetType(TParentTestClass).GetIndexedProperty('Items');
  CheckParameterParents('indexed property',lProperty,lProperty.IndexParameters,1);
end;


procedure TTestRttiParent.TestRecordMethodParameterParent;

var
  lMethod: TRttiMethod;

begin
  lMethod:=FCtx.GetType(TypeInfo(TParentTestRecord)).GetMethod('Run');
  AssertNotNull('Record method found',lMethod);
  CheckParameterParents('record method',lMethod,lMethod.GetParameters,1);
end;


procedure TTestRttiParent.TestInterfaceMethodParameterParent;

var
  lType: TRttiType;
  lMethod: TRttiMethod;

begin
  lType:=FCtx.GetType(TypeInfo(IParentTest));
  lMethod:=lType.GetMethod('Run');
  AssertNotNull('Interface method found',lMethod);
  AssertSame('Parent of an interface method is the interface type',lType,lMethod.Parent);
  CheckParameterParents('interface method',lMethod,lMethod.GetParameters,1);
end;


procedure TTestRttiParent.TestProcedureTypeParameterParent;

var
  lType: TRttiProcedureType;

begin
  lType:=FCtx.GetType(TypeInfo(TParentTestProc)) as TRttiProcedureType;
  CheckParameterParents('procedure type',lType,lType.GetParameters,2);
end;


procedure TTestRttiParent.TestMethodTypeParameterParent;

var
  lType: TRttiMethodType;

begin
  lType:=FCtx.GetType(TypeInfo(TParentTestMethod)) as TRttiMethodType;
  CheckParameterParents('method type',lType,lType.GetParameters,1);
end;


procedure TTestRttiParent.TestParentSameAfterSecondLookup;

var
  lFirst, lSecond: TRttiParameterArray;
  lMethod: TRttiMethod;

begin
  lMethod:=FCtx.GetType(TParentTestClass).GetMethod('Run');
  lFirst:=lMethod.GetParameters;
  lSecond:=FCtx.GetType(TParentTestClass).GetMethod('Run').GetParameters;
  AssertSame('The parameter object is reused',lFirst[0],lSecond[0]);
  AssertSame('Its Parent is still the method',lMethod,lSecond[0].Parent);
end;


initialization
  RegisterTest(TTestRttiParent);
end.
