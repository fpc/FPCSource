program tcustomattr37;

{ attributes on the fields of a variant part are in the record's RTTI, as
  Delphi lists them: several lists before one field, one list before several
  names (each name gets it), a field after another in the same branch, and a
  nested variant part; attributes before an anonymous case go to the first
  field of its first branch, ahead of that field's own; a generic record
  whose method has an attribute, specialized first as the type of a variant
  part's field: the attribute stays the method's, and neither field gets it }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

{$RTTI EXPLICIT METHODS([vcPublic]) FIELDS([vcPublic])}

type
  MarkAttribute = class(TCustomAttribute)
  public
    constructor Create;
  end;

  TagAttribute = class(TCustomAttribute)
  public
    Tag: LongInt;
    constructor Create(aTag: LongInt);
  end;

  TRec = record
    Lead: LongInt;
    case LongInt of
      0: (A: LongInt);
      1: ([Mark] B: Single);
      2: ([Tag(2)] C, D: Word);
      3: (E: Byte;
          [Mark] [Tag(3)] F: Byte);
      4: (case Byte of
            0: ([Tag(4)] G: LongInt);
            1: (H: LongInt));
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
      0: ([Tag(5)] A: LongInt);
      1: (B: Single);
  end;

  TGenRec<T> = record
    X: T;
    [Mark]
    procedure M;
  end;

  TGenHolder = record
    case LongInt of
      0: (G: TGenRec<LongInt>);
      1: (I: LongInt);
  end;

constructor MarkAttribute.Create;
begin
  inherited Create;
end;

constructor TagAttribute.Create(aTag: LongInt);
begin
  inherited Create;
  Tag := aTag;
end;

procedure TGenRec<T>.M;
begin
end;

var
  gCode: LongInt = 0;

procedure Fail(const aWhat: string);
begin
  inc(gCode);
  writeln('FAIL ', gCode, ': ', aWhat);
end;

{ the field's attributes, written as M for Mark and the number for Tag }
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
        if Result <> '?' then
          Fail(aName + ': listed twice');
        Result := '';
        lTable := lList^[lIdx]^.AttributeTable;
        if Assigned(lTable) then
          for lAttrIdx := 0 to lTable^.AttributeCount - 1 do
            begin
              lAttr := GetAttribute(lTable, lAttrIdx);
              if lAttr is MarkAttribute then
                Result := Result + 'M'
              else if lAttr is TagAttribute then
                Result := Result + Chr(Ord('0') + TagAttribute(lAttr).Tag)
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

var
  lList: PExtendedFieldInfoTable;
  lHolder: TGenHolder;
  lMethods: PRecordMethodInfoTable;
  lIdx, lFound: Integer;
  lAttr: TCustomAttribute;
begin
  if GetFieldList(TypeInfo(TRec), lList) <> 9 then
    Fail('field count');
  FreeMem(lList);
  Check(TypeInfo(TRec), 'Lead', '');
  Check(TypeInfo(TRec), 'A', '');
  Check(TypeInfo(TRec), 'B', 'M');
  Check(TypeInfo(TRec), 'C', '2');
  Check(TypeInfo(TRec), 'D', '2');
  Check(TypeInfo(TRec), 'E', '');
  Check(TypeInfo(TRec), 'F', 'M3');
  Check(TypeInfo(TRec), 'G', '4');
  Check(TypeInfo(TRec), 'H', '');

  Check(TypeInfo(TOuterOnly), 'Lead', '');
  Check(TypeInfo(TOuterOnly), 'A', 'M');
  Check(TypeInfo(TOuterOnly), 'B', '');
  Check(TypeInfo(TBoth), 'Lead', '');
  Check(TypeInfo(TBoth), 'A', 'M5');
  Check(TypeInfo(TBoth), 'B', '');

  lHolder.I := 3;
  if lHolder.G.X <> 3 then
    Fail('layout');
  lHolder.G.M;
  lFound := 0;
  for lIdx := 0 to GetMethodList(TypeInfo(TGenRec<LongInt>), lMethods, True) - 1 do
    if lMethods^[lIdx]^.Name = 'M' then
      begin
        inc(lFound);
        if not Assigned(lMethods^[lIdx]^.AttributeTable) or
           (lMethods^[lIdx]^.AttributeTable^.AttributeCount <> 1) then
          Fail('M: attribute count')
        else
          begin
            lAttr := GetAttribute(lMethods^[lIdx]^.AttributeTable, 0);
            if not (lAttr is MarkAttribute) then
              Fail('M: not Mark');
            lAttr.Free;
          end;
      end;
  FreeMem(lMethods);
  if lFound <> 1 then
    Fail('M listed ' + Chr(Ord('0') + lFound) + ' times');
  Check(TypeInfo(TGenRec<LongInt>), 'X', '');
  Check(TypeInfo(TGenHolder), 'G', '');
  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
