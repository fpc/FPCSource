{ %skipcpu=jvm }

{ As tintfattrfirst, for a generic attribute class in Delphi mode, with and without its suffix. }
program tintfattrfirst2;

{$mode delphi}

uses
  SysUtils, TypInfo;

const
  Beside = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F24}';

type
  TBaseAttribute = class(TCustomAttribute)
    Value: LongInt;
    constructor Create(aValue: LongInt);
  end;

  TagAttribute<T> = class(TBaseAttribute)
  end;

  { beside a constant of the short name }
  BesideAttribute<T> = class(TBaseAttribute)
  end;

  { the GUID is the constant of the class without the suffix }
  TBox<T> = class
  const
    Guid = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F21}';
  end;

  TBoxAttribute<T> = class
  const
    Guid = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F22}';
  end;

  {$M+}
  IBox = interface
    [TBox<LongInt>.Guid]
    procedure First;
  end;

  IBeside = interface
    [Beside<LongInt>(3)]
    procedure First;
  end;

  IShort = interface
    [Tag<LongInt>(1)]
    procedure First;
  end;

  IFull = interface
    [TagAttribute<string>(2)]
    procedure First;
  end;

constructor TBaseAttribute.Create(aValue: LongInt);
begin
  Value := aValue;
end;

var
  Errors: LongInt = 0;

procedure Check(aInfo: PTypeInfo; aClass: TClass; aValue: LongInt);
var
  lTable: PAttributeTable;
  lAttr: TCustomAttribute;
begin
  lTable := PInterfaceData(GetTypeData(aInfo))^.MethodTable^.Method[0]^.AttributeTable;
  if not Assigned(lTable) or (lTable^.AttributeCount <> 1) then
  begin
    writeln(aInfo^.Name, ': no attribute');
    Inc(Errors);
    exit;
  end;
  lAttr := GetAttribute(lTable, 0);
  if (lAttr.ClassType <> aClass) or (TBaseAttribute(lAttr).Value <> aValue) then
  begin
    writeln(aInfo^.Name, ': ', lAttr.ClassName);
    Inc(Errors);
  end;
  lAttr.Free;
end;

const
  AGuid: TGUID = '{0C1A6E1B-2C0B-4C1D-9B0B-5B1E3D0A7F21}';
begin
  if not CompareMem(@PInterfaceData(GetTypeData(TypeInfo(IBox)))^.GUID, @AGuid, SizeOf(TGUID)) then
  begin
    writeln('IBox: wrong GUID');
    Inc(Errors);
  end;
  Check(TypeInfo(IBeside), BesideAttribute<LongInt>, 3);
  Check(TypeInfo(IShort), TagAttribute<LongInt>, 1);
  Check(TypeInfo(IFull), TagAttribute<string>, 2);
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
