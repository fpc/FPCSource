program tcustomattr37;

{ attributes on the fields of a variant part are in the record's RTTI, as
  Delphi lists them: several lists before one field, one list before several
  names (each name gets it), a field after another in the same branch, and a
  nested variant part }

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

constructor MarkAttribute.Create;
begin
  inherited Create;
end;

constructor TagAttribute.Create(aTag: LongInt);
begin
  inherited Create;
  Tag := aTag;
end;

var
  gCode: LongInt = 0;

procedure Fail(const aWhat: string);
begin
  inc(gCode);
  writeln('FAIL ', gCode, ': ', aWhat);
end;

{ the field's attributes, written as M for Mark and the number for Tag }
function Describe(const aName: string): string;
var
  lList: PExtendedFieldInfoTable;
  lCount, lIdx, lAttrIdx: Integer;
  lTable: PAttributeTable;
  lAttr: TCustomAttribute;
begin
  Result := '?';
  lCount := GetFieldList(TypeInfo(TRec), lList);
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

procedure Check(const aName, aWant: string);
var
  lGot: string;
begin
  lGot := Describe(aName);
  if lGot <> aWant then
    Fail(aName + ': got "' + lGot + '", want "' + aWant + '"');
end;

var
  lList: PExtendedFieldInfoTable;
begin
  if GetFieldList(TypeInfo(TRec), lList) <> 9 then
    Fail('field count');
  FreeMem(lList);
  Check('Lead', '');
  Check('A', '');
  Check('B', 'M');
  Check('C', '2');
  Check('D', '2');
  Check('E', '');
  Check('F', 'M3');
  Check('G', '4');
  Check('H', '');
  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
