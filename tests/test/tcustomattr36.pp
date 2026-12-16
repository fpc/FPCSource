program tcustomattr36;

{ nil as an attribute argument for a class reference, a class instance, a
  pointer, a dynamic array and a procedural parameter: the attribute receives
  nil, and so does its argument data }

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  typinfo;

type
  KlassAttribute = class(TCustomAttribute)
  public
    Cls: TClass;
    constructor Create(aClass: TClass);
  end;

  ObjAttribute = class(TCustomAttribute)
  public
    Obj: TObject;
    constructor Create(aObj: TObject);
  end;

  PtrAttribute = class(TCustomAttribute)
  public
    P: Pointer;
    constructor Create(aP: Pointer);
  end;

  TBytesT = array of Byte;
  ArrAttribute = class(TCustomAttribute)
  public
    A: TBytesT;
    constructor Create(const aA: TBytesT);
  end;

  TProcT = procedure;
  ProcAttribute = class(TCustomAttribute)
  public
    F: TProcT;
    constructor Create(aF: TProcT);
  end;

  {$M+}
  [Klass(nil)]
  [Obj(nil)]
  [Ptr(nil)]
  [Arr(nil)]
  [Proc(nil)]
  TThing = class
  end;
  {$M-}

procedure Nothing;
begin
end;

constructor KlassAttribute.Create(aClass: TClass);
begin
  inherited Create;
  Cls := TObject;
  Cls := aClass;
end;

constructor ObjAttribute.Create(aObj: TObject);
begin
  inherited Create;
  Obj := Self;
  Obj := aObj;
end;

constructor PtrAttribute.Create(aP: Pointer);
begin
  inherited Create;
  P := @P;
  P := aP;
end;

constructor ArrAttribute.Create(const aA: TBytesT);
begin
  inherited Create;
  SetLength(A, 1);
  A := aA;
end;

constructor ProcAttribute.Create(aF: TProcT);
begin
  inherited Create;
  F := @Nothing;
  F := aF;
end;

var
  gCode: LongInt = 0;

procedure Fail(const aWhat: string);
begin
  inc(gCode);
  writeln('FAIL ', gCode, ': ', aWhat);
end;

var
  lTable: PAttributeTable;
  lAttr: TCustomAttribute;
  lIdx: Integer;
begin
  lTable := GetAttributeTable(TypeInfo(TThing));
  if lTable^.AttributeCount <> 5 then
    Fail('count');
  for lIdx := 0 to 3 do
    if (lTable^.AttributesList[lIdx].ArgLen <> SizeOf(Pointer)) or
       (PPointer(lTable^.AttributesList[lIdx].ArgData)^ <> nil) then
      Fail('argument data ' + Chr(Ord('0') + lIdx));
  if (lTable^.AttributesList[4].ArgLen <> SizeOf(CodePointer)) or
     (PCodePointer(lTable^.AttributesList[4].ArgData)^ <> nil) then
    Fail('argument data 4');

  lAttr := GetAttribute(lTable, 0);
  if not (lAttr is KlassAttribute) or (KlassAttribute(lAttr).Cls <> nil) then
    Fail('class reference');
  lAttr.Free;
  lAttr := GetAttribute(lTable, 1);
  if not (lAttr is ObjAttribute) or (ObjAttribute(lAttr).Obj <> nil) then
    Fail('class instance');
  lAttr.Free;
  lAttr := GetAttribute(lTable, 2);
  if not (lAttr is PtrAttribute) or (PtrAttribute(lAttr).P <> nil) then
    Fail('pointer');
  lAttr.Free;
  lAttr := GetAttribute(lTable, 3);
  if not (lAttr is ArrAttribute) or (Length(ArrAttribute(lAttr).A) <> 0) then
    Fail('dynamic array');
  lAttr.Free;
  lAttr := GetAttribute(lTable, 4);
  if not (lAttr is ProcAttribute) or Assigned(ProcAttribute(lAttr).F) then
    Fail('procedural');
  lAttr.Free;

  if gCode <> 0 then
    Halt(gCode);
  writeln('ok');
end.
