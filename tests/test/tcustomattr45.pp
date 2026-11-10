program tcustomattr45;

{ attributes before an anonymous case go to the first field of its first
  branch, ahead of that field's own, as Delphi lists them }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

{$RTTI EXPLICIT FIELDS([vcPublic])}

type
  MarkAttribute = class(TCustomAttribute)
  public
    constructor Create;
  end;

  TagAttribute = class(TCustomAttribute)
  public
    constructor Create;
  end;

  TOuterOnly = record
    Lead: LongInt;
    [Mark]
    case LongInt of
      0: (A: LongInt);
      1: (B: Single);
  end;

  TBoth = record
    Lead: LongInt;
    [Mark]
    case LongInt of
      0: ([Tag] A: LongInt);
      1: (B: Single);
  end;

constructor MarkAttribute.Create;
begin
  inherited Create;
end;

constructor TagAttribute.Create;
begin
  inherited Create;
end;

var
  gCode: LongInt = 0;

procedure Fail(const aWhat: string);
begin
  inc(gCode);
  writeln('FAIL ', gCode, ': ', aWhat);
end;

{ the field's attributes, M for Mark and T for Tag }
function Describe(aType: PTypeInfo; const aName: string): string;
var
  lList: PExtendedFieldInfoTable;
  lCount, lIdx, lAttrIdx: Integer;
  lTable: PAttributeTable;
  lAttr: TCustomAttribute;
begin
  Result := '?';
  lCount := GetFieldList(aType, lList);
  for lIdx := 0 to lCount - 1 do
    if lList^[lIdx]^.Name^ = aName then
      begin
        Result := '';
        lTable := lList^[lIdx]^.AttributeTable;
        if Assigned(lTable) then
          for lAttrIdx := 0 to lTable^.AttributeCount - 1 do
            begin
              lAttr := GetAttribute(lTable, lAttrIdx);
              if lAttr is MarkAttribute then
                Result := Result + 'M'
              else if lAttr is TagAttribute then
                Result := Result + 'T'
              else
                Result := Result + 'x';
              lAttr.Free;
            end;
      end;
  FreeMem(lList);
end;

procedure Check(aType: PTypeInfo; const aName, aWant: string);
var
  lGot: string;
begin
  lGot := Describe(aType, aName);
  if lGot <> aWant then
    Fail(aType^.Name + '.' + aName + ': got "' + lGot + '", want "' + aWant + '"');
end;

begin
  Check(TypeInfo(TOuterOnly), 'Lead', '');
  Check(TypeInfo(TOuterOnly), 'A', 'M');
  Check(TypeInfo(TOuterOnly), 'B', '');
  Check(TypeInfo(TBoth), 'Lead', '');
  Check(TypeInfo(TBoth), 'A', 'MT');
  Check(TypeInfo(TBoth), 'B', '');
  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
