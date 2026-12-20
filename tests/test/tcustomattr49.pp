program tcustomattr49;

{ TypeInfo of a type and a class reference are taken as attribute arguments,
  as Delphi takes them: the attribute receives the value, and the argument
  data refers to the type's RTTI.  Among them a type of another unit, a type
  whose RTTI nothing else needs, the class being declared, TypeInfo of a
  class for a class reference parameter and a type declared inside a
  routine. }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo, classes;

type
  TEvent = class
  end;

  TOther = class(TEvent)
  end;

  { only the attribute needs its RTTI }
  TOnlyHere = record
    X: LongInt;
  end;

  InfoAttribute = class(TCustomAttribute)
  public
    Info: PTypeInfo;
    constructor Create(aInfo: PTypeInfo);
  end;

  KlassAttribute = class(TCustomAttribute)
  public
    Cls: TClass;
    constructor Create(aClass: TClass);
  end;

  PairAttribute = class(TCustomAttribute)
  public
    Info: PTypeInfo;
    Cls: TClass;
    Name: string;
    constructor Create(aInfo: PTypeInfo; aClass: TClass; const aName: string);
  end;

  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  {$M+}
  [Info(TypeInfo(TEvent))]
  [Info(TypeInfo(LongInt))]
  [Info(TypeInfo(TOnlyHere))]
  [Klass(TOther)]
  [Pair(TypeInfo(AnsiString), TOther, 'p')]
  [Ptr(TypeInfo(TEvent))]
  [Info(TypeInfo(TComponent))]
  [Klass(TStringList)]
  [Klass(TypeInfo(TEvent))]
  TThing = class
  end;

  {$RTTI EXPLICIT FIELDS([vcPublic])}
  TSelf = class
  public
    [Info(TypeInfo(TSelf))]
    [Klass(TSelf)]
    FSelf: LongInt;
  end;
  {$M-}

constructor InfoAttribute.Create(aInfo: PTypeInfo);
begin
  inherited Create;
  Info := aInfo;
end;

constructor KlassAttribute.Create(aClass: TClass);
begin
  inherited Create;
  Cls := aClass;
end;

constructor PairAttribute.Create(aInfo: PTypeInfo; aClass: TClass; const aName: string);
begin
  inherited Create;
  Info := aInfo;
  Cls := aClass;
  Name := aName;
end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := aP;
end;

var
  gCode: LongInt = 0;

procedure Fail(const aWhat: string);
begin
  inc(gCode);
  writeln('FAIL ', gCode, ': ', aWhat);
end;

{ the type the first argument's data refers to }
function ArgType(aTable: PAttributeTable; aIdx: Integer): PTypeInfo;
var
  lEntry: ^TAttributeEntry;
begin
  lEntry := @aTable^.AttributesList[aIdx];
  if (lEntry^.ArgLen < SizeOf(Pointer)) or not Assigned(PPointer(lEntry^.ArgData)^) then
    Result := nil
  else
    Result := PPTypeInfo(PPointer(lEntry^.ArgData)^)^;
end;

{ for a type whose RTTI nothing but the attribute may ask for: checked by its
  name, since TypeInfo here would ask for it too }
procedure CheckInfoNamed(aTable: PAttributeTable; aIdx: Integer; const aName: string; const aRow: string);
var
  lAttr: TCustomAttribute;
  lInfo: PTypeInfo;
begin
  lAttr := GetAttribute(aTable, aIdx);
  if not (lAttr is InfoAttribute) then
    Fail(aRow + ': not an InfoAttribute')
  else if not Assigned(InfoAttribute(lAttr).Info) or (InfoAttribute(lAttr).Info^.Name <> aName) then
    Fail(aRow + ': value');
  lAttr.Free;
  lInfo := ArgType(aTable, aIdx);
  if not Assigned(lInfo) or (lInfo^.Name <> aName) then
    Fail(aRow + ': argument data');
end;

procedure CheckInfo(aTable: PAttributeTable; aIdx: Integer; aWant: PTypeInfo; const aRow: string);
var
  lAttr: TCustomAttribute;
begin
  lAttr := GetAttribute(aTable, aIdx);
  if not (lAttr is InfoAttribute) then
    Fail(aRow + ': not an InfoAttribute')
  else if InfoAttribute(lAttr).Info <> aWant then
    Fail(aRow + ': value');
  lAttr.Free;
  if ArgType(aTable, aIdx) <> aWant then
    Fail(aRow + ': argument data');
end;

procedure CheckKlass(aTable: PAttributeTable; aIdx: Integer; aWant: TClass; const aRow: string);
var
  lAttr: TCustomAttribute;
begin
  lAttr := GetAttribute(aTable, aIdx);
  if not (lAttr is KlassAttribute) then
    Fail(aRow + ': not a KlassAttribute')
  else if KlassAttribute(lAttr).Cls <> aWant then
    Fail(aRow + ': value');
  lAttr.Free;
  if ArgType(aTable, aIdx) <> aWant.ClassInfo then
    Fail(aRow + ': argument data');
end;

{ a type declared inside an ordinary routine }
procedure CheckLocal;
type
  TE = (eA, eB);
  [Info(TypeInfo(TE))]
  TTagged = record
    X: LongInt;
  end;
var
  lTable: PAttributeTable;
begin
  lTable := GetAttributeTable(TypeInfo(TTagged));
  if not Assigned(lTable) or (lTable^.AttributeCount <> 1) then
    Fail('local: count')
  else
    CheckInfo(lTable, 0, TypeInfo(TE), 'local');
end;

var
  lTable: PAttributeTable;
  lFields: PExtendedFieldInfoTable;
  lAttr: TCustomAttribute;
begin
  lTable := GetAttributeTable(TypeInfo(TThing));
  if lTable^.AttributeCount <> 9 then
    Fail('count');
  CheckInfo(lTable, 0, TypeInfo(TEvent), 'class');
  CheckInfo(lTable, 1, TypeInfo(LongInt), 'ordinal');
  CheckInfoNamed(lTable, 2, 'TOnlyHere', 'record');
  CheckKlass(lTable, 3, TOther, 'class reference');

  lAttr := GetAttribute(lTable, 4);
  if not (lAttr is PairAttribute) then
    Fail('pair: not a PairAttribute')
  else if (PairAttribute(lAttr).Info <> TypeInfo(AnsiString)) or
          (PairAttribute(lAttr).Cls <> TOther) or
          (PairAttribute(lAttr).Name <> 'p') then
    Fail('pair: value');
  lAttr.Free;
  if ArgType(lTable, 4) <> TypeInfo(AnsiString) then
    Fail('pair: argument data');
  { the second argument follows the first }
  if PPTypeInfo(PPointer(PByte(lTable^.AttributesList[4].ArgData) + SizeOf(Pointer))^)^ <> TOther.ClassInfo then
    Fail('pair: second argument data');

  lAttr := GetAttribute(lTable, 5);
  if not (lAttr is PtrAttribute) then
    Fail('pointer: not a PtrAttribute')
  else if PtrAttribute(lAttr).P <> TypeInfo(TEvent) then
    Fail('pointer: value');
  lAttr.Free;

  CheckInfo(lTable, 6, TypeInfo(TComponent), 'class of another unit');
  CheckKlass(lTable, 7, TStringList, 'class reference of another unit');
  CheckKlass(lTable, 8, TEvent, 'TypeInfo for a class reference');

  if GetFieldList(TypeInfo(TSelf), lFields) <> 1 then
    Fail('self: field count')
  else
    begin
      lTable := lFields^[0]^.AttributeTable;
      if not Assigned(lTable) or (lTable^.AttributeCount <> 2) then
        Fail('self: count')
      else
        begin
          CheckInfo(lTable, 0, TypeInfo(TSelf), 'self, TypeInfo');
          CheckKlass(lTable, 1, TSelf, 'self, class reference');
        end;
    end;
  FreeMem(lFields);

  CheckLocal;

  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
