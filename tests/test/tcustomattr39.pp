program tcustomattr39;

{ a generic record whose method has an attribute, specialized first as the
  type of a variant part's field: the attribute stays the method's, and
  neither field gets it }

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

  TGenRec<T> = record
    X: T;
    [Mark]
    procedure M;
  end;

  TRec = record
    case LongInt of
      0: (G: TGenRec<LongInt>);
      1: (I: LongInt);
  end;

constructor MarkAttribute.Create;
begin
  inherited Create;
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

{ the number of attributes of the field aName of aType, -1 if it is not listed }
function FieldAttrs(aType: PTypeInfo; const aName: string): Integer;
var
  lList: PExtendedFieldInfoTable;
  lIdx: Integer;
begin
  Result := -1;
  for lIdx := 0 to GetFieldList(aType, lList) - 1 do
    if lList^[lIdx]^.Name^ = aName then
      if Assigned(lList^[lIdx]^.AttributeTable) then
        Result := lList^[lIdx]^.AttributeTable^.AttributeCount
      else
        Result := 0;
  FreeMem(lList);
end;

var
  lRec: TRec;
  lMethods: PRecordMethodInfoTable;
  lIdx, lFound: Integer;
  lAttr: TCustomAttribute;
begin
  lRec.I := 3;
  if lRec.G.X <> 3 then
    Fail('layout');
  lRec.G.M;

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
  if FieldAttrs(TypeInfo(TGenRec<LongInt>), 'X') <> 0 then
    Fail('X has attributes');
  if FieldAttrs(TypeInfo(TRec), 'G') <> 0 then
    Fail('G has attributes');

  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
