{ %skipcpu=jvm }

{ The first member of an interface that has no GUID can have an attribute: the bracket
  behind "interface" holds one where it names an attribute class, and the GUID otherwise. }
program tintfattrfirst;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}

uses
  TypInfo;

const
  Guid1 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F21}';
  { an attribute class wins over a constant of the same name, as in Delphi }
  Tagged = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F22}';
  Numbered = 1;
  Guid5 = '{0C1A6E1B-2C0B-4C1D-9B';
  Guid8 = '0B-5B1E3D0A7F26}';
  Guid6 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F27}';

type
  MarkAttribute = class(TCustomAttribute)
    Value: LongInt;
    constructor Create;
    constructor Create(aValue: LongInt);
    constructor Create(aInfo: Pointer);
  end;

  Plain = class(MarkAttribute)
  const
    Guid4 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F25}';
  end;

  generic Tag<T> = class(MarkAttribute)
  end;

  TaggedAttribute = class(MarkAttribute)
  end;

  NumberedAttribute = class(MarkAttribute)
  end;

  THolder = class
  const
    Guid2 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F23}';
  end;

  { no attribute classes }
  AnsiStringAttribute = class
  end;

  Guid6Attribute = class
  end;

  TGuidText = AnsiString;
  generic TGuidTextAttribute<T> = class
  end;

  { a part of a GUID }
  Guid5Attribute = class(MarkAttribute)
  end;

  Guid8Attribute = class(MarkAttribute)
  end;

  generic TBox<T> = class
  const
    Guid9 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F2B}';
  end;

  generic TBoxAttribute<T> = class(MarkAttribute)
  const
    Guid9 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F2C}';
  end;

  { a member of the class without the suffix }
  TConst = class
  const
    Guid7 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F28}';
  end;

  TConstAttribute = class(MarkAttribute)
  const
    Guid7 = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F29}';
  end;

  {$M+}
  INoGuid = interface
    [Mark(1)]
    procedure First;
    [Mark(2)]
    procedure Second;
  end;

  ISeveral = interface(INoGuid)
    [Mark, Plain(3)]
    [MarkAttribute(4)]
    function First: LongInt;
  end;

  IOwnType = interface
    [Mark(TypeInfo(IOwnType))]
    procedure First;
  end;

  ILiteral = interface
    ['{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F20}']
    [Mark(5)]
    procedure First;
  end;

  IConstant = interface
    [Guid1]
    [Mark(6)]
    procedure First;
  end;

  ITagged = interface
    [Tagged]
    [Tagged(7)]
    procedure First;
  end;

  INumbered = interface
    [Numbered(9)]
    procedure First;
  end;

  IQualified = interface
    [tintfattrfirst.Mark(13)]
    procedure First;
  end;

  IQualifiedFull = interface
    [tintfattrfirst.MarkAttribute]
    procedure First;
  end;

  IGenericClass = interface
    [specialize Tag<LongInt>(14)]
    procedure First;
  end;

  { a specialization with the interface itself }
  IOwnGeneric = interface
    [specialize Tag<IOwnGeneric>(16)]
    procedure First;
  end;

  generic IGeneric<T> = interface
    [Mark(15)]
    procedure First(aValue: T);
  end;
  IGenericInt = specialize IGeneric<LongInt>;

  IProperty = interface
    function GetValue: LongInt;
  end;

  IPropertyFirst = interface(IProperty)
    [Mark(10)]
    property Value: LongInt read GetValue;
    [Mark(11)]
    procedure First;
  end;

  { GUIDs that are expressions }
  ICast = interface
    [AnsiString('{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F24}')]
    procedure First;
  end;

  IClassConst = interface
    [THolder.Guid2]
    procedure First;
  end;

  IUnitConst = interface
    [tintfattrfirst.Guid1]
    procedure First;
  end;

  IUnitTagged = interface
    [tintfattrfirst.Tagged(12)]
    procedure First;
  end;

  { a class with the suffix that is no attribute class }
  INoAttribute = interface
    [Guid6]
    procedure First;
  end;

  IUnitNoAttribute = interface
    [tintfattrfirst.Guid6]
    procedure First;
  end;

  { a constant of an attribute class }
  IAttributeConst = interface
    [Plain.Guid4]
    procedure First;
  end;

  IGenericCast = interface
    [TGuidText('{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F24}')]
    procedure First;
  end;

  IUnitClassConst = interface
    [tintfattrfirst.TConst.Guid7]
    procedure First;
  end;

  ISum = interface
    [Guid5 + '0B-5B1E3D0A7F26}']
    procedure First;
  end;

  ISumRight = interface
    ['{0C1A6E1B-2C0B-4C1D-9B' + Guid8]
    procedure First;
  end;

  IBox = interface
    [specialize TBox<LongInt>.Guid9]
    procedure First;
  end;

  {$interfaces corba}
  ICorba = interface
    [Mark(8)]
    procedure First;
  end;
  {$interfaces com}

constructor MarkAttribute.Create;
begin
  Value := -1;
end;

constructor MarkAttribute.Create(aValue: LongInt);
begin
  Value := aValue;
end;

constructor MarkAttribute.Create(aInfo: Pointer);
begin
  if aInfo = TypeInfo(IOwnType) then
    Value := -2;
end;

var
  Errors: LongInt = 0;

{ the values of the attributes of a method, in their order }
procedure Check(aMethods: PIntfMethodTable; aIndex: LongInt; const aExpected: array of LongInt; const aName: string);
var
  lTable: PAttributeTable;
  lAttr: TCustomAttribute;
  lCount, i: LongInt;
begin
  if not Assigned(aMethods) or (aMethods^.RTTICount <> aMethods^.Count) or (aIndex >= aMethods^.Count) then
  begin
    writeln(aName, ': no method information');
    Inc(Errors);
    exit;
  end;
  lTable := aMethods^.Method[aIndex]^.AttributeTable;
  lCount := 0;
  if Assigned(lTable) then
    lCount := lTable^.AttributeCount;
  if lCount <> Length(aExpected) then
  begin
    writeln(aName, ': ', lCount, ' attributes');
    Inc(Errors);
    exit;
  end;
  for i := 0 to lCount - 1 do
  begin
    lAttr := GetAttribute(lTable, i);
    if (lAttr as MarkAttribute).Value <> aExpected[i] then
    begin
      writeln(aName, ': attribute ', i, ' is ', MarkAttribute(lAttr).Value);
      Inc(Errors);
    end;
    lAttr.Free;
  end;
end;

procedure CheckGuid(aInfo: PTypeInfo; const aGuid: TGUID; const aName: string);
begin
  if CompareByte(PInterfaceData(GetTypeData(aInfo))^.GUID, aGuid, SizeOf(TGUID)) <> 0 then
  begin
    writeln(aName, ': wrong GUID');
    Inc(Errors);
  end;
end;

const
  NoGuid: TGUID = (D1: 0; D2: 0; D3: 0; D4: (0, 0, 0, 0, 0, 0, 0, 0));
  AGuid1: TGUID = Guid1;
  AGuid2: TGUID = THolder.Guid2;
  AGuid3: TGUID = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F24}';
  AGuid4: TGUID = Plain.Guid4;
  AGuid5: TGUID = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F26}';
  AGuid6: TGUID = Guid6;
  AGuid7: TGUID = TConst.Guid7;
  AGuid9: TGUID = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F2B}';

function Methods(aInfo: PTypeInfo): PIntfMethodTable;
begin
  Methods := PInterfaceData(GetTypeData(aInfo))^.MethodTable;
end;

begin
  Check(Methods(TypeInfo(INoGuid)), 0, [1], 'INoGuid.First');
  Check(Methods(TypeInfo(INoGuid)), 1, [2], 'INoGuid.Second');
  CheckGuid(TypeInfo(INoGuid), NoGuid, 'INoGuid');
  Check(Methods(TypeInfo(ISeveral)), 0, [-1, 3, 4], 'ISeveral.First');
  Check(Methods(TypeInfo(IOwnType)), 0, [-2], 'IOwnType.First');
  Check(Methods(TypeInfo(ILiteral)), 0, [5], 'ILiteral.First');
  Check(Methods(TypeInfo(IConstant)), 0, [6], 'IConstant.First');
  CheckGuid(TypeInfo(IConstant), AGuid1, 'IConstant');
  Check(Methods(TypeInfo(ITagged)), 0, [-1, 7], 'ITagged.First');
  CheckGuid(TypeInfo(ITagged), NoGuid, 'ITagged');
  Check(Methods(TypeInfo(INumbered)), 0, [9], 'INumbered.First');
  Check(Methods(TypeInfo(IQualified)), 0, [13], 'IQualified.First');
  Check(Methods(TypeInfo(IQualifiedFull)), 0, [-1], 'IQualifiedFull.First');
  Check(Methods(TypeInfo(IGenericClass)), 0, [14], 'IGenericClass.First');
  Check(Methods(TypeInfo(IGenericInt)), 0, [15], 'IGenericInt.First');
  Check(Methods(TypeInfo(IOwnGeneric)), 0, [16], 'IOwnGeneric.First');
  Check(Methods(TypeInfo(IPropertyFirst)), 0, [11], 'IPropertyFirst.First');
  CheckGuid(TypeInfo(IPropertyFirst), NoGuid, 'IPropertyFirst');
  CheckGuid(TypeInfo(ICast), AGuid3, 'ICast');
  CheckGuid(TypeInfo(IClassConst), AGuid2, 'IClassConst');
  CheckGuid(TypeInfo(IUnitConst), AGuid1, 'IUnitConst');
  Check(Methods(TypeInfo(IUnitTagged)), 0, [12], 'IUnitTagged.First');
  CheckGuid(TypeInfo(INoAttribute), AGuid6, 'INoAttribute');
  CheckGuid(TypeInfo(IUnitNoAttribute), AGuid6, 'IUnitNoAttribute');
  CheckGuid(TypeInfo(IAttributeConst), AGuid4, 'IAttributeConst');
  CheckGuid(TypeInfo(IGenericCast), AGuid3, 'IGenericCast');
  CheckGuid(TypeInfo(IUnitClassConst), AGuid7, 'IUnitClassConst');
  CheckGuid(TypeInfo(ISum), AGuid5, 'ISum');
  CheckGuid(TypeInfo(ISumRight), AGuid5, 'ISumRight');
  CheckGuid(TypeInfo(IBox), AGuid9, 'IBox');
  Check(PInterfaceRawData(GetTypeData(TypeInfo(ICorba)))^.MethodTable, 0, [8], 'ICorba.First');
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
