{ %RECOMPILE }
program tcustomattr51;

{ the attributes written on a generic type's declaration are in the type information of each of its
  specializations, wherever the specialization is made; a type that inherits from a specialization has
  only its own }

{$mode delphi}

uses
  TypInfo, ucustomattr51a;

type
  [TTag('local')]
  TLocal<T> = class
  end;

  [TTag('self')]
  TSelf<T> = class
    function AsLongInt: TSelf<LongInt>;
  end;

  [TTag('own')]
  TChildOwn = class(TBox<LongInt>)
  end;

  TChildPlain = class(TBox<LongInt>)
  end;

function TSelf<T>.AsLongInt: TSelf<LongInt>;
begin
  Result := nil;
end;

procedure Check(aInfo: PTypeInfo; const aExpected: array of String; aCode: LongInt);
var
  table: PAttributeTable;
  attr: TCustomAttribute;
  i: LongInt;
begin
  table := GetAttributeTable(aInfo);
  if Length(aExpected) = 0 then
    begin
      if Assigned(table) and (table^.AttributeCount <> 0) then
        Halt(aCode);
      Exit;
    end;
  if not Assigned(table) or (table^.AttributeCount <> Length(aExpected)) then
    Halt(aCode);
  for i := 0 to High(aExpected) do
    begin
      attr := GetAttribute(table, i);
      if not (attr is TTagAttribute) or (TTagAttribute(attr).Text <> aExpected[i]) then
        Halt(aCode + 100);
      attr.Free;
    end;
end;

procedure CheckPrivate(aInfo: PTypeInfo; aCode: LongInt);
var
  table: PAttributeTable;
  attr: TCustomAttribute;
begin
  table := GetAttributeTable(aInfo);
  if not Assigned(table) or (table^.AttributeCount <> 1) then
    Halt(aCode);
  attr := GetAttribute(table, 0);
  if not (attr is TPrivateAttribute) then
    Halt(aCode + 100);
  attr.Free;
end;

procedure CheckClass(aInfo: PTypeInfo; aClass: TClass; aCode: LongInt);
var
  table: PAttributeTable;
  attr: TCustomAttribute;
begin
  table := GetAttributeTable(aInfo);
  if not Assigned(table) or (table^.AttributeCount <> 1) then
    Halt(aCode);
  attr := GetAttribute(table, 0);
  if attr.ClassType <> aClass then
    Halt(aCode + 100);
  attr.Free;
end;

procedure CheckSum(aInfo: PTypeInfo; aExpected, aCode: LongInt);
var
  table: PAttributeTable;
  attr: TCustomAttribute;
begin
  table := GetAttributeTable(aInfo);
  if not Assigned(table) or (table^.AttributeCount <> 1) then
    Halt(aCode);
  attr := GetAttribute(table, 0);
  if not (attr is TSumAttribute) or (TSumAttribute(attr).Sum <> aExpected) then
    Halt(aCode + 100);
  attr.Free;
end;

{ the stored arguments of the first attribute equal those of the same attribute on a type
  that is not generic }
procedure CheckArgs(aInfo, aPlain: PTypeInfo; aCode: LongInt);
var
  table, plain: PAttributeTable;
begin
  table := GetAttributeTable(aInfo);
  plain := GetAttributeTable(aPlain);
  if not Assigned(table) or not Assigned(plain) then
    Halt(aCode);
  if (table^.AttributesList[0].ArgLen = 0) or
     (table^.AttributesList[0].ArgLen <> plain^.AttributesList[0].ArgLen) or
     (CompareByte(table^.AttributesList[0].ArgData^, plain^.AttributesList[0].ArgData^,
        table^.AttributesList[0].ArgLen) <> 0) then
    Halt(aCode + 100);
end;

begin
  Check(TypeInfo(TBox<LongInt>), ['class', 'n42'], 1);
  Check(TypeInfo(TBoxOfLongInt), ['class', 'n42'], 2);
  Check(TypeInfo(TBox<AnsiString>), ['class', 'n42'], 3);
  Check(BoxOfByteInfo, ['class', 'n42'], 4);
  Check(TypeInfo(TPair<Byte>), ['record'], 5);
  Check(TypeInfo(IGet<LongInt>), ['interface'], 6);
  Check(TypeInfo(TArr<LongInt>), ['array'], 7);
  Check(TypeInfo(TProc<LongInt>), ['procvar'], 8);
  Check(TypeInfo(TContainer.TNested<LongInt>), ['nested'], 9);
  Check(TypeInfo(TLocal<LongInt>), ['local'], 10);
  Check(TypeInfo(TSelf<LongInt>), ['self'], 11);
  Check(TypeInfo(TSelf<Byte>), ['self'], 12);
  Check(TypeInfo(TChildOwn), ['own'], 13);
  Check(TypeInfo(TChildPlain), [], 14);
  CheckPrivate(TypeInfo(TPrivBox<LongInt>), 15);
  { the declaration's constructor, Create(1, 20) with its default }
  CheckSum(TypeInfo(TDefaultBox<LongInt>), 1030, 16);
  CheckSum(TypeInfo(TThreeBox<LongInt>), 2123, 17);
  CheckArgs(TypeInfo(TThreeBox<LongInt>), TypeInfo(TPlainThree), 18);
  Check(TypeInfo(TDerivedBox<LongInt>), ['derived'], 19);
  CheckClass(TypeInfo(TDerivedBox<LongInt>), TDerivedTagAttribute, 20);
  Check(TypeInfo(TRef<LongInt>), ['reference'], 21);
  Writeln('ok');
end.
